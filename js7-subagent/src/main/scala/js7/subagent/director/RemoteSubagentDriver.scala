package js7.subagent.director

import cats.effect.{Deferred, FiberIO, IO, Ref, Resource, ResourceIO}
import cats.syntax.flatMap.*
import com.typesafe.config.Config
import js7.base.Js7Version
import js7.base.catsutils.CatsEffectExtensions.{catchIntoChecked, left, right, startAndForget}
import js7.base.catsutils.CatsExtensions.orThrow
import js7.base.configutils.Configs.RichConfig
import js7.base.crypt.Signed
import js7.base.io.process.ProcessSignal
import js7.base.io.process.ProcessSignal.SIGKILL
import js7.base.log.Logger.syntax.*
import js7.base.log.{CorrelId, CorrelIdWrapped, Logger}
import js7.base.monixlike.MonixLikeExtensions.onErrorRestartLoop
import js7.base.monixutils.{AsyncVariable, Switch}
import js7.base.problem.Checked.*
import js7.base.problem.{Checked, Problem}
import js7.base.service.Service
import js7.base.stream.Numbered
import js7.base.time.ScalaTime.*
import js7.base.time.Timestamp
import js7.base.utils.CatsUtils.syntax.logWhenItTakesLonger
import js7.base.utils.ScalaUtils.syntax.*
import js7.base.utils.{AsyncLock, DelayConf, Delayer, SetOnce}
import js7.base.version.Version
import js7.base.web.HttpClient
import js7.common.http.configuration.RecouplingStreamReaderConf
import js7.common.system.PlatformInfos.currentPlatformInfo
import js7.data.controller.ControllerId
import js7.data.event.{AnyKeyedEvent, EventId, KeyedEvent, Stamped}
import js7.data.item.{InventoryItemKey, ItemRevision, SignableItem}
import js7.data.order.OrderEvent.OrderProcessed
import js7.data.order.{Order, OrderId, OrderOutcome}
import js7.data.other.HeartbeatTiming
import js7.data.subagent.Problems.{ProcessLostDueToResetProblem, ProcessLostDueToRestartProblem, ProcessLostProblem, SubagentIsShuttingDownProblem, SubagentNotDedicatedProblem, SubagentShutDownBeforeProcessStartProblem}
import js7.data.subagent.SubagentCommand.{AttachSignedItem, CoupleDirector, DedicateSubagent, DetachProcessedOrders, KillProcess, ReleaseEvents, StartOrderProcess}
import js7.data.subagent.SubagentItemStateEvent.{SubagentCouplingFailed, SubagentDedicated, SubagentDied, SubagentReset, SubagentRestarted}
import js7.data.subagent.{SubagentCommand, SubagentDirectorState, SubagentItem, SubagentItemState, SubagentRunId}
import js7.data.workflow.Workflow
import js7.journal.Journal
import js7.journal.problems.Problems.JournalKilledProblem
import js7.subagent.configuration.SubagentConf
import js7.subagent.director.RemoteSubagentDriver.*
import scala.concurrent.duration.Deadline.now
import scala.concurrent.duration.FiniteDuration

// TODO Some bookkeeping desired?
// - Which operations (SubagentCommand) on SubagentItem are ongoing?
// - dedicate, couple, reset, delete, ...
// - Which operations may overlap with, wait for or cancel the older?

private final class RemoteSubagentDriver[S <: SubagentDirectorState[S]] private(
  // Change of disabled does not change this subagentItem.
  // Then, it differs from the original SubagentItem
  val subagentItem: SubagentItem,
  protected val api: HttpSubagentApi,
  protected val journal: Journal[S],
  controllerId: ControllerId,
  protected val conf: RemoteSubagentDriver.Conf,
  protected val recouplingStreamReaderConf: RecouplingStreamReaderConf,
  eventReleaser: EventReleaser)
extends
  Service.TrivialReleasable, SubagentDriver:

  protected type State = S

  private val logger = Logger.withPrefix[this.type](subagentItem.pathRev.toString)
  private val resetLock = AsyncLock()
  private val cmdDispatcher = SubagentCommandDispatcher(subagentId, postQueuedCommand)
  private val initiallyCoupled = SetOnce[SubagentRunId]
  private val attachedItemKeys = AsyncVariable(Map.empty[InventoryItemKey, Option[ItemRevision]])
  @volatile private var lastSubagentRunId: Option[SubagentRunId] = None
  /** The SubagentRunId of the last successful CoupleDirector. */
  @volatile private var coupledSubagentRunId: Option[SubagentRunId] = None
  /** The Subagent understands DetachProcessedOrders. Otherwise, ReleaseEvents detaches.
    * COMPATIBLE with v2.9.1: A Subagent v2.9.1 does not understand DetachProcessedOrders. */
  @volatile private var subagentDetachesProcessedOrders = false
  @volatile private var shuttingDown = false
  /** Dedicated or coupled, maybe still without heartbeat. */
  @volatile private var isDedicatedOrCoupledForReset = false
  private val _releaseEventListener = Ref.unsafe[IO, IO[Unit]](IO.unit)
  private var _eventListener: RemoteSubagentEventListener = null.asInstanceOf

  assert(!api.isLocal)

  protected def release =
    IO.both(cmdDispatcher.shutdown, stopEventListener)
      .*>(eventReleaser.stop)
      .*>(api.tryLogout.void)
      .logWhenItTakesLonger(s"RemoteSubagentDriver($subagentId).stop")

  def startObserving =
    startEventListener

  private def startEventListener: IO[Unit] =
    Service:
      RemoteSubagentEventListener(
        subagentId, conf, recouplingStreamReaderConf, api, journal,
        onOrderProcessed, releaseEvents, onSubagentDied, dedicateOrCouple,
        emitSubagentCouplingFailed, () => isCoupled, untilServiceStopRequested)
    .allocated.flatMap: (eventListener, releaseEventListener) =>
      _eventListener = eventListener
      _releaseEventListener.set(releaseEventListener)

  private def stopEventListener: IO[Unit] =
    IO.defer:
      _releaseEventListener.getAndSet(IO.unit).flatten.guarantee:
        IO:
          _eventListener = null.asInstanceOf

  def startMovedSubagent(previous: RemoteSubagentDriver[S]): IO[Unit] =
    logger.debugIO:
      //previous.stopDispatcherAndEmitProcessLostEvents(None) *>
      IO.race(
        untilServiceStopRequested,
        initiallyCoupled.io)
      .flatMap:
        case Left(())/*stopped*/ => IO.unit
        case Right(subagentRunId) =>
          IO:
            logger.debug:
              s"startMovedSubagent(${previous.lastSubagentRunId} $previous ${previous.hashCode
              }): this=$subagentRunId"
          // Does not work, so we kill all processes. TODO Do we kill them?
          //if (previous.lastSubagentRunId contains subagentRunId)
          //  // Same SubagentRunId continues. So we transfer the command queue.
          //  cmdDispatcher.enqueueExecutes(previous.cmdDispatcher)
          //else
          //  previous.stopDispatcherAndEmitProcessLostEvents(None)
          //.*>(IO.unit/*cmdDispatcher.start(subagentRunId)*/)

  def stopWorkflowJobs(workflow: Workflow) =
    // TODO stop RemoteSubagentDriver jobs (and detach Workflows and JobResources!)
    IO.unit

  def reset(force: Boolean, dontContinue: Boolean = false): IO[Unit] =
    logger.debugIO:
      resetLock.lock(IO.defer:
        val wasHeartbeating = isHeartbeating
        // A just coupled Subagent may not yet be heartbeating.
        // Without Shutdown, it would remain dedicated to the old AgentRunId.
        val wasDedicatedOrCoupled = isDedicatedOrCoupledForReset
        isDedicatedOrCoupledForReset = false
        // Stop listening events before we mark order processes as lost.
        // Eventual event from Subagent must not interfere without
        // OrderProcessed .processLost.
        // Unfortunately, this will inhibit SubagentShutdown event, too.
        stopEventListener
          .productR:
            IO.whenA((wasHeartbeating || wasDedicatedOrCoupled || force) && !suppressResetShutdown):
              // One shot. Processes are killed only if Subagent is reachable.
              // May delay ProcessLost and SubagentReset for connection timeout.
              tryShutdownSubagent(processSignal = Some(SIGKILL), dropEventsAfter = Some(0.s))
          .productR:
            onSubagentDied(ProcessLostDueToResetProblem, SubagentReset)
          .productR:
            IO.unlessA(dontContinue):
              startEventListener)

  private def suppressResetShutdown =
    conf.config.hasPath("js7.tests.RemoteSubagentDriver.suppressResetShutdown")

  def tryShutdownForRemoval: IO[Unit] =
    logger.debugIO:
      IO.defer:
        shuttingDown = true
        // Wait until no Order is being processed
        orderToDeferred.stop
        // Emit event and change state ???
      .productR:
        eventReleaser.stop
      .productR:
        tryShutdownSubagent(Some(SIGKILL), dropEventsAfter = Some(0.s))
      .productR:
        cmdDispatcher.shutdown

  private def tryShutdownSubagent(
    processSignal: Option[ProcessSignal],
    dropEventsAfter: Option[FiniteDuration])
  : IO[Unit] =
    IO.defer:
      shuttingDown = true
      api
        .executeSubagentCommand(Numbered(0,
          SubagentCommand.ShutDown(
            processSignal,
            restart = true,
            dropEventsAfter = dropEventsAfter,
            dontWaitForDirector = dropEventsAfter.isDefined ? true/*COMPATIBLE with v2.9.0*/)))
        .orThrow.void
        .timeoutTo(conf.subagentResetTimeout, IO:
          logger.error:
            s"$subagentId did not respond to Shutdown command for ${conf.subagentResetTimeout}")
        .handleError: t => // Ignore when Subagent is unreachable
          logger.error(s"SubagentCommand.ShutDown => ${t.toStringWithCauses}")

  private def dedicateOrCouple: IO[Checked[(SubagentRunId, EventId)]] =
    logger.debugIO:
      IO:
        // Set before the commands are sent. The Subagent may execute DedicateSubagent
        // even when we are canceled (by reset) before we have got the response.
        // Then, reset must shut down the Subagent, otherwise it would remain dedicated.
        isDedicatedOrCoupledForReset = true
      .productR:
        currentSubagentItemState
          .flatMapT: subagentItemState =>
            dedicateOrCouple2(subagentItemState)

  private def dedicateOrCouple2(subagentItemState: SubagentItemState)
  : IO[Checked[(SubagentRunId, EventId)]] =
    subagentItemState.subagentRunId match
      case None =>
        dedicate.flatMapT: response =>
          couple(response.subagentRunId, response.subagentEventId)
            .mapmap: eventId =>
              (response.subagentRunId, eventId)

      case Some(subagentRunId) =>
        couple(subagentRunId, subagentItemState.eventId)
          .mapmap(subagentRunId -> _)

  private def dedicate: IO[Checked[DedicateSubagent.Response]] =
    logger.debugIO:
      journal.aggregate.map(_.agentRunId).flatMap: agentRunId =>
        postCommandUntilSucceeded:
          DedicateSubagent(subagentId, subagentItem.agentPath, agentRunId, controllerId)
        .flatMap: response =>
          // Version check not required because JSON itself is incompatible
          //checkCompatibility(response.version).flatTraverse: _ =>
          journal.persist:
            subagentId <-: SubagentDedicated(response.subagentRunId, Some(currentPlatformInfo()))
          .ifPersisted: _ =>
            IO:
              lastSubagentRunId = Some(response.subagentRunId)
              // COMPATIBLE with v2.9.1: Until CoupleDirector tells us, we expect a Subagent v2.9.1
              subagentDetachesProcessedOrders = false
              shuttingDown = false
          .rightAs(response)

  private def couple(subagentRunId: SubagentRunId, eventId: EventId): IO[Checked[EventId]] =
    logger.traceIO:
      cancelAndFailWhenStopping:
        (subagentRunId, eventId).tailRecM: (subagentRunId, eventId) =>
          val cmd = CoupleDirector(subagentId, subagentRunId, eventId, conf.heartbeatTiming,
            // When coupling the first time, we don't know the processed Orders
            // which have not yet been detached. So we let the Subagent detach them.
            // Later, no StartOrderProcess command must be in flight, so only the first time.
            detachProcessedOrdersUntilEventId = !coupledSubagentRunId.contains(subagentRunId))
          api.login(onlyIfNotLoggedIn = true)
            .productR:
              api.executeSubagentCommand(Numbered(0, cmd))
            //.map(_.flatMap: response =>
            //  checkCompatibility(response.version))
            .flatMap:
              case Left(SubagentNotDedicatedProblem) =>
                orderToDeferred.unsafeToMap.size match
                  case 0 => logger.info("Subagent restarted")
                  case n => logger.warn(s"Subagent restarted, $n Order processes are lost")
                onSubagentDied(ProcessLostDueToRestartProblem, SubagentRestarted) *>
                  dedicate.flatMap:
                    case Left(problem) =>
                      logger.warn(s"DedicateSubagent failed: $problem")
                      IO.left(subagentRunId -> eventId).andWait(reconnectErrorDelay)
                    case Right(response) =>
                      // Couple the new SubagentRunId, too (required to tell the Subagent our mode
                      // and to learn the Director's version for compatibility)
                      IO.left(response.subagentRunId -> response.subagentEventId)

              case Left(problem) =>
                logger.warn(s"CoupleDirector failed: $problem")
                emitSubagentCouplingFailed(Some(problem))
                  .as(Left(subagentRunId -> eventId))
                  .andWait(reconnectErrorDelay)

              case Right(response) =>
                IO:
                  coupledSubagentRunId = Some(subagentRunId)
                  // COMPATIBLE with v2.9.1
                  subagentDetachesProcessedOrders =
                    DetachProcessedOrders.isKnownBy(response.version)
                  Right(subagentRunId -> eventId)
        .flatTap: (subagentRunId, _) =>
          IO.defer:
            shuttingDown = false
            initiallyCoupled.trySet(subagentRunId)
            cmdDispatcher.start(subagentRunId) // Dispatcher may have been stopped after SubagentReset
              .productR:
                eventReleaser.start(subagentRunId): eventId =>
                  cmdDispatcher.postCommandDirectly(subagentRunId, ReleaseEvents(eventId))
        .map((_, eventId) => Right(eventId))

  // May run concurrently with onStartOrderProcessFailed !!!
  // We make sure that only one OrderProcessed event is emitted.
  /** Emit OrderProcessed(ProcessLost) and `subagentDiedEvent`. */
  private def onSubagentDied(processLostProblem: ProcessLostProblem, subagentDiedEvent: SubagentDied)
  : IO[Unit] =
    stopDispatcherAndEmitProcessLostEvents(processLostProblem, Some(subagentDiedEvent))

  /** Emit OrderProcessed(ProcessLost) and optionally a `subagentDiedEvent` event. */
  def stopDispatcherAndEmitProcessLostEvents(
    processLostProblem: ProcessLostProblem,
    subagentDiedEvent: Option[SubagentDied])
  : IO[Unit] =
    // Subagent died and lost its state
    // Emit OrderProcessed(Disrupted(ProcessLost)) for each processing order.
    // Then optionally subagentDiedEvent
    logger.debugIO("stopDispatcherAndEmitProcessLostEvents", s"$processLostProblem, $subagentDiedEvent"):
      orderToDeferred.removeAll.flatMap: oToD =>
        val orderIds = oToD.keys
        IO.whenA(subagentDiedEvent.isDefined):
          cmdDispatcher.stopAndFailCommands *>
            eventReleaser.stop
        .productR:
          attachedItemKeys.update(_ => IO.pure(Map.empty))
        .productR:
          journal.persist: state =>
            orderIds.view.flatMap(state.idToOrder.get)
              .flatMap(_.ifProcessing(subagentId))
              .map: order =>
                order.id <-: state.orderProcessLostIfRestartable(order, processLostProblem)
              .toVector.sortBy(_.key: OrderId) // for prettier logging
              .concat:
                subagentDiedEvent.map(subagentId <-: _)
        .orThrow
        .flatMap: persisted =>
          persisted.keyedEvents.foldMapMI:
            case KeyedEvent(orderId: OrderId, orderProcessed: OrderProcessed) =>
              oToD(orderId).complete(orderProcessed).void
            case _ => IO.unit

  // May run concurrently with onSubagentDied !!!
  // Be sure that only on OrderProcessed event is emitted!
  private def onStartOrderProcessFailed(
    startOrderProcess: StartOrderProcess,
    orderProcessed: OrderProcessed)
  : IO[Checked[Unit]] =
    journal
      .persist: state =>
        state.idToOrder.get(startOrderProcess.orderId)
          .filter(o => // Just to be sure, condition should always be true:
            o.state == Order.Processing(subagentId) &&
              o.workflowPosition == startOrderProcess.order.workflowPosition)
          .map(_.id <-: orderProcessed)
          .toList
      .rightAs(())

  /** Continue a recovered processing Order. */
  def recoverOrderProcessing(order: Order[Order.Processing]) =
    requireServiceIsNotStopping.flatMapT: _ =>
      startOrderProcessing(order, order.state.timeoutAt)

  def startOrderProcessing(order: Order[Order.Processing], timeoutAt: Option[Timestamp])
  : IO[Checked[FiberIO[OrderProcessed]]] =
    logger.traceIO("startOrderProcessing", order.id):
      requireServiceIsNotStopping.flatMapT: _ =>
        startProcessingOrder2(order, timeoutAt)

  private def startProcessingOrder2(
    order: Order[Order.Processing],
    timeoutAt: Option[Timestamp])
  : IO[Checked[FiberIO[OrderProcessed]]] =
    orderToDeferred.insert(order.id, Deferred.unsafe)
      // OrderProcessed event will fulfill and remove the Deferred
      .flatMapT: deferred =>
        orderToExecuteDefaultArguments(order)
          .flatMapT: defaultArguments =>
            // The Subagent must have detached a previous Order with same OrderId before it
            // accepts a new StartOrderProcess for the same Order.
            // A queued DetachProcessedOrders command precedes this StartOrderProcess command.
            // COMPATIBLE with v2.9.1: A Subagent v2.9.1 detaches when releasing the OrderProcessed
            // event.
            IO.unlessA(subagentDetachesProcessedOrders):
              eventReleaser.awaitReleased(order.id)
            *>
              cmdDispatcher.executeCommand:
                StartOrderProcess(order, defaultArguments, timeoutAt)
          .catchIntoChecked
          .recoverFromProblemWith: problem =>
            logger.trace(s"💥 startProcessingOrder2: $problem")
            startProcessingOrderFailed(order, problem)
              .map(Right(_))
          .productR:
            deferred.get
          .start
          .map(Right(_))

  private def startProcessingOrderFailed(order: Order[Order.Processing], problem: Problem)
  : IO[Unit] =
    orderToDeferred.remove(order.id).flatMap:
      case None =>
        // Deferred has already been completed and removed
        IO:
          if problem != CommandDispatcher.StoppedProblem then
            // onSubagentDied has stopped all queued StartOrderProcess commands
            logger.info(s"${order.id} got OrderProcessed, so we ignore $problem")

      case Some(deferred) =>
        val orderProcessed = problem match
          case SubagentIsShuttingDownProblem =>
            OrderProcessed.processLost(SubagentShutDownBeforeProcessStartProblem)
          case CommandDispatcher.StoppedProblem =>
            OrderProcessed.processLostUnchecked(problem)
          case _ =>
            OrderProcessed(OrderOutcome.Disrupted(problem))
        journal.persist(order.id <-: orderProcessed)
          .orThrow
          .productR:
            deferred.complete(orderProcessed).void

  /** Called after the events have been persisted, before the OrderProcessed follow-ups. */
  private def releaseEvents(stampedEvents: Vector[Stamped[AnyKeyedEvent]], lastEventId: EventId)
  : IO[Unit] =
    detachProcessedOrders(stampedEvents, lastEventId) *>
      eventReleaser.releaseInBackground(stampedEvents, lastEventId)

  /** Enqueues DetachProcessedOrders for the processed Orders until `lastEventId`.
    *
    * The command queue is processed sequentially. So, DetachProcessedOrders follows a
    * maybe still repeated StartOrderProcess, which the Subagent still detects as a duplicate.
    * And DetachProcessedOrders precedes the next StartOrderProcess of the same Order,
    * because the follow-ups of OrderProcessed run after this.
    */
  private def detachProcessedOrders(
    stampedEvents: Vector[Stamped[AnyKeyedEvent]],
    lastEventId: EventId)
  : IO[Unit] =
    IO.defer:
      IO.whenA(subagentDetachesProcessedOrders
        && stampedEvents.exists(_.value.event.isInstanceOf[OrderProcessed])
      ):
        // Enqueue immediately, await the response in background
        cmdDispatcher.enqueueCommand(DetachProcessedOrders(lastEventId))
          .flatMap { response =>
            response.handleProblem: problem =>
              logger.warn(s"DetachProcessedOrders => $problem")
            .startAndForget
          }

  /** Doesn't block the caller, runs in background. */
  def killProcess(orderId: OrderId, signal: ProcessSignal): IO[Unit] =
    // The caller must not be blocked, otherwise the whole OrderMotor pipeline blocks !!!
    //
    // Enqueue command immediately, await response in background
    // Despite killProcess is executed in background, the KillProcess command precedes any other
    // command arriving later.
    // This way, we are sure to kill only the current process (not any process started in future).
    cmdDispatcher.enqueueCommand(KillProcess(orderId, signal))
      .flatMap: response =>
        response.map:
          // TODO Stop postQueuedCommand loop for this OrderId
          // Subagent may have been restarted
          case Left(problem) => logger.error(s"killProcess $orderId => $problem")
          case Right(_) =>
        .startAndForget

  private def postCommandUntilSucceeded(command: SubagentCommand): IO[command.Response] =
    logger.traceIO("postCommandUntilSucceeded", command.toShortString):
      DelayConf.default.runIO: delayer =>
        cancelAndFailWhenStopping:
          api.login(onlyIfNotLoggedIn = true)
            .*>(api.executeSubagentCommand(Numbered(0, command)).orThrow)
            .map(_.asInstanceOf[command.Response])
            .onErrorRestartLoop(()): (throwable, _, retry) =>
              logger.warn:
                s"${command.getClass.simpleScalaName} command failed: ${throwable.toStringWithCauses}"
              emitSubagentCouplingFailed(Some(Problem.reverseThrowable(throwable)))
                *> delayer.sleep
                *> retry(())

  private def cancelAndFailWhenStopping[A](io: IO[A]): IO[A] =
    IO.race(untilServiceStopRequested, io)
      .flatMap:
        case Left(()) =>
          logger.debug("◼️ cancelAndFailWhenStopping!")
          IO.raiseError(Problem(s"$toString is being stopped").throwable)

        case Right(a) =>
          IO.pure(a)

  private def emitSubagentCouplingFailed(maybeProblem: Option[Problem]): IO[Unit] =
    logger.debugIO("emitSubagentCouplingFailed", maybeProblem):
      // TODO Suppress duplicate errors
      journal.persist:
        _.idToSubagentItemState.checked(subagentId)
          .map: subagentItemState =>
            val problem = maybeProblem
              .orElse(subagentItemState.problem)
              .getOrElse(Problem.pure("decoupled"))
            (!subagentItemState.problem.contains(problem)).thenList:
              subagentId <-: SubagentCouplingFailed(problem)
      .recoverFromProblem:
        case JournalKilledProblem =>
          logger.debug("emitSubagentCouplingFailed => JournalKilledProblem")
      .orThrow
      .void
      .onError: t =>
        // Error isn't logged until stopEventListener has been called
        IO(logger.error("emitSubagentCouplingFailed => " + t.toStringWithCauses))

  private def enqueueCommandAndForget(cmd: SubagentCommand.Queueable): IO[Unit] =
    cmdDispatcher
      .enqueueCommand(cmd)
      .map(_
        .orThrow/*???*/
        .handleError(t =>
          logger.error(s"${cmd.toShortString} => ${t.toStringWithCauses}",
            t.nullIfNoStackTrace))
        .startAndForget/* Don't await response */)

  private def postQueuedCommand(
    numberedCommand: Numbered[SubagentCommand.Queueable],
    subagentRunId: SubagentRunId,
    processingAllowed: Switch.ReadOnly)
  : IO[Checked[Unit]] =
    val command = numberedCommand.value
    lazy val commandString = numberedCommand.copy(value = command.toShortString).toString
    logger.traceIO("postQueuedCommand", commandString):
      DelayConf.default.run[IO]: delayer =>
        val retryAfterError = new RetryAfterError(processingAllowed.whenOff, delayer)
        var isRetry = false

        // For a StartOrderProcess command: the Deferred awaiting the OrderProcessed event
        val orderProcessedDeferred = command match
          case command: StartOrderProcess => orderToDeferred.get(command.orderId)
          case _ => None

        // When a failed StartOrderProcess command has reached the Subagent despite the error,
        // the OrderProcessed event may arrive before the command is repeated.
        // COMPATIBLE with v2.9.1: Then a Subagent v2.9.1, which detaches the Order with
        // ReleaseEvents, would no longer detect the duplicate and would start the process again.
        // (A Subagent detaching with DetachProcessedOrders detects the duplicate.)
        def isObsoleteRetry = isRetry &&
          command.match
            case command: StartOrderProcess =>
              orderToDeferred.get(command.orderId) != orderProcessedDeferred
            case _ => false

        ().tailRecM: _ =>
          // TODO Use processingAllowed when Order is being canceled
          currentSubagentItemState
            .flatMapT: subagentItemState =>
              processingAllowed.isOff.flatMap: isStopped =>
                // Double-check subagentRunId to be sure.
                if isStopped || !subagentItemState.subagentRunId.contains(subagentRunId) then
                  logger.debug(s"postQueuedCommand($commandString) stopped")
                  IO.right(())
                else if isObsoleteRetry then
                  logger.debug:
                    s"postQueuedCommand($commandString) is not repeated because the Order has been processed"
                  IO.right(())
                else
                  dependentSignedItems(command).flatMapT: signedItems =>
                    postQueuedCommand2(numberedCommand, signedItems)
            .attempt
            .flatMap:
              case Left(throwable) =>
                // An exception means, it is unclear whether the Subagent has executed the command,
                // for example after a TCP "Connection reset" (JS-2291).
                // The Subagent executes a repeated command idempotently, so we repeat it.
                // A missing item is a Problem, not an exception, and is not repeated.
                isRetry = true
                retryAfterError(Problem.reverseThrowable(throwable))

              case Right(checked @ Left(problem)) =>
                if HttpClient.isTemporaryUnreachableStatus(problem.httpStatusCode) then
                  // We don't check the error type,
                  // because it seems impossible to properly detect recoverable errors.
                  // Instead, we repeat the command until we are being stopped due
                  // to heartbeat timeout detection or other reason.
                  isRetry = true
                  retryAfterError(problem)
                else
                  IO.right(checked)

              case Right(checked @ Right(_)) =>
                IO.right(checked)
        .flatMap:
          case Left(SubagentNotDedicatedProblem) =>
            logger.debug(s"⚠️ $commandString => SubagentNotDedicatedProblem => ProcessLost")
            command match
              case command: StartOrderProcess =>
                orderToDeferred.remove(command.orderId)
                  // Delay to let onSubagentDied go ahead and let it handle all orders at once
                  //?.delayBy(100.ms)
                  .flatMap:
                    case None =>
                      // OrderProcessed has already been emitted by onSubagentDied)
                      // The command does not fail:
                      IO.right(())

                    case Some(deferred) =>
                      // The RemoteSubagentEventListener should do the same for all lost processes
                      // at once, but just in case the RemoteSubagentEventListener does run, we emit
                      // an OrderProcess event here.
                      val orderProcessed =
                        OrderProcessed.processLostUnchecked(SubagentNotDedicatedProblem)
                      onStartOrderProcessFailed(command, orderProcessed)
                        .flatTapT: _ =>
                          deferred.complete(orderProcessed)
                            .as(Checked.unit)
              case _ =>
                IO.right(SubagentNotDedicatedProblem)

          case Left(problem) =>
            processingAllowed.isOff.flatMap(if _ then
              // If postQueuedCommand gives up because the dispatcher has stopped, it returns
              // Right(()). EventReleaser then counts that EventId as released, which only lets a
              // waiting StartOrderProcess through early. That only happens when the Subagent dies
              // or is reset, and then queued commands fail anyway.
              logger.debug:
                s"⚠️  postQueuedCommand($commandString) error after stop ignored: $problem"
              IO.right(())
            else
              IO.left(problem))

          case Right(()) => IO.right(())
  end postQueuedCommand

  private final class RetryAfterError(whenStopped: IO[Unit], delayer: Delayer[IO]):
    private val startedAt = now
    private var lastWarning: Option[String] = None
    private var warningCount = 0

    def apply(problem: Problem): IO[Either[Unit, Right[Nothing, Unit]]] =
      IO
        .race(
          whenStopped.as(Right(Right(()))),
          retry(problem))
        .map(_.merge)

    private def retry(problem: Problem): IO[Left[Unit, Nothing]] =
      IO.defer:
        warningCount += 1
        val warning = problem.throwableOption match
          case None => problem.toString
          case Some(t) => t.toStringWithCauses
        if lastWarning.contains(warning) then
          logger.debug(s"⚠️  Retry warning #$warningCount (${startedAt.elapsed.pretty}): $warning")
        else
          lastWarning = Some(warning)
          logger.warn(s"Retry warning #$warningCount: $warning")
        delayer.sleep // Retry
          .as(Left(()))

  private def postQueuedCommand2(
    numberedCommand: Numbered[SubagentCommand.Queueable],
    signedItems: Seq[Signed[SignableItem]])
  : IO[Checked[Unit]] =
    IO.defer:
      val command = numberedCommand.value
      val cmd =
        if signedItems.isEmpty then
          numberedCommand
        else
          val correlId = CorrelId.current
          numberedCommand.copy(
            value = SubagentCommand.Batch(signedItems
              .map(AttachSignedItem(_): SubagentCommand)
              .appended(command)
              .map(CorrelIdWrapped(correlId, _))))
      api.executeSubagentCommand(cmd)
        .flatMapT: _ =>
          attachedItemKeys
            .updateDirect:
              _ ++ signedItems.view.map(_.value.keyAndRevision)
            .as(Checked.unit)

  private def dependentSignedItems(command: SubagentCommand)
  : IO[Checked[Seq[Signed[SignableItem]]]] =
    command match
      case startOrderProcess: StartOrderProcess =>
        attachedItemKeys.value.flatMap: alreadyAttached =>
          signableItemsForOrderProcessing(startOrderProcess.order.workflowPosition)
            .map(_.map(_.filterNot: signed =>
              alreadyAttached.get(signed.value.key) contains signed.value.itemRevision))
      case _ =>
        IO.right(Nil)

  protected def isHeartbeating: Boolean =
    Option(_eventListener).fold(false)(_.isHeartbeating)

  protected def isShuttingDown =
    shuttingDown

  def serverMeteringScope() =
    Option(_eventListener).flatMap:
      _.serverMeteringScope()

  private def currentSubagentItemState: IO[Checked[SubagentItemState]] =
    journal.aggregate.map(_.idToSubagentItemState.checked(subagentId))

  override def toString =
    s"RemoteSubagentDriver(${subagentItem.pathRev})"


object RemoteSubagentDriver:
  private val reconnectErrorDelay = 5.s/*TODO*/
  private val MinimumSubagentVersion = Version.mayThrow("2.8.1")

  private[director] def service[S <: SubagentDirectorState[S]](
    subagentItem: SubagentItem,
    api: HttpSubagentApi,
    journal: Journal[S],
    controllerId: ControllerId,
    conf: RemoteSubagentDriver.Conf,
    recouplingStreamReaderConf: RecouplingStreamReaderConf)
  : ResourceIO[RemoteSubagentDriver[S]] =
    for
      eventReleaser <- Resource.eval(EventReleaser(subagentItem.id, conf.releaseEventsDelay))
      driver <- Service.resource:
        new RemoteSubagentDriver(
          subagentItem, api, journal, controllerId, conf, recouplingStreamReaderConf,
          eventReleaser)
    yield
      driver

  private[director] def checkCompatibility(subagentVersion: Option[Version]): Checked[Unit] =
    subagentVersion.forall: v =>
      v == Js7Version || v >= MinimumSubagentVersion
    .orLeft:
      Problem.pure(s"Subagent version $subagentVersion is not supported")


  final case class Conf(
    commitDelay: FiniteDuration,
    heartbeatTiming: HeartbeatTiming,
    subagentResetTimeout: FiniteDuration,
    releaseEventsDelay: FiniteDuration,
    subagentConf: SubagentConf):

    export subagentConf.config

  object Conf:
    def fromConfig(subagentConf: SubagentConf, commitDelay: FiniteDuration): Conf =
      import subagentConf.config
      new Conf(
        commitDelay = commitDelay,
        HeartbeatTiming(
          heartbeat =
            config.finiteDuration("js7.subagent-driver.heartbeat").orThrow
              .min(config.finiteDuration("js7.web.client.keep-alive").orThrow),
          heartbeatTimeout = config.finiteDuration("js7.subagent-driver.heartbeat-timeout").orThrow),
        subagentResetTimeout = config.finiteDuration("js7.subagent-driver.reset-timeout").orThrow,
        releaseEventsDelay =
          config.finiteDuration("js7.subagent-driver.release-events-delay").orThrow,
        subagentConf)
