package js7.subagent.director

import cats.effect.{Deferred, FiberIO, IO, ResourceIO}
import cats.syntax.all.*
import js7.base.catsutils.CatsEffectExtensions.{catchIntoChecked, startAndForget}
import js7.base.catsutils.CatsExtensions.orThrow
import js7.base.fs2utils.StreamExtensions.interruptWhenF
import js7.base.io.process.ProcessSignal
import js7.base.log.Logger
import js7.base.log.Logger.syntax.*
import js7.base.problem.Checked.*
import js7.base.problem.{Checked, Problem}
import js7.base.service.Service
import js7.base.stream.Numbered
import js7.base.time.Timestamp
import js7.base.utils.CatsUtils.syntax.logWhenMethodTakesLonger
import js7.base.utils.ProgramTermination
import js7.base.utils.ScalaUtils.syntax.*
import js7.common.system.PlatformInfos.currentPlatformInfo
import js7.core.command.CommandMeta
import js7.data.controller.ControllerId
import js7.data.event.KeyedEvent.NoKey
import js7.data.event.{Event, EventId, EventRequest, KeyedEvent, Stamped}
import js7.data.order.OrderEvent.OrderProcessed
import js7.data.order.{Order, OrderId, OrderOutcome}
import js7.data.subagent.Problems.{SubagentIsShuttingDownProblem, SubagentShutDownBeforeProcessStartProblem}
import js7.data.subagent.SubagentCommand.{AttachSignedItem, DedicateSubagent}
import js7.data.subagent.SubagentItemStateEvent.{SubagentDedicated, SubagentRestarted}
import js7.data.subagent.{SubagentCommand, SubagentDirectorState, SubagentEvent, SubagentItem, SubagentItemStateEvent}
import js7.data.workflow.Workflow
import js7.journal.Journal
import js7.subagent.configuration.SubagentConf
import js7.subagent.priority.ServerMeteringLiveScope
import js7.subagent.{LocalSubagentApi, Subagent}

private final class LocalSubagentDriver[S <: SubagentDirectorState[S]] private(
  // Change of subagent.disabled does not change this subagentItem.
  // Then, it differs from the original SubagentItem
  val subagentItem: SubagentItem,
  subagent: Subagent,
  protected val journal: Journal[S],
  controllerId: ControllerId,
  protected val subagentConf: SubagentConf)
extends SubagentDriver, Service.StoppableByRequest:
  protected type State = S

  private val logger = Logger.withPrefix[this.type](subagentItem.pathRev.toString)
  private val whenSubagentShutdown = Deferred.unsafe[IO, Unit]
  // isDedicated when this Director gets activated after fail-over.
  private val wasRemoteAndDedicatedBeforeFailover = subagent.isDedicated
  protected val api = LocalSubagentApi(subagent)
  @volatile private var _testFailover = false

  subagent.suppressJournalLogging(true) // Events are logged by the Director's Journal

  protected def isHeartbeating = true

  protected def isShuttingDown = false

  protected def startService =
    IO.unlessA(wasRemoteAndDedicatedBeforeFailover):
      dedicate.map(_.orThrow)
    *>
      runService:
        untilServiceStopRequested

  private def dedicate: IO[Checked[Unit]] =
    logger.debugIO:
      journal.aggregate.map(_.agentRunId).flatMap: agentRunId =>
        subagent.executeDedicateSubagent:
          DedicateSubagent(subagentId, subagentItem.agentPath, agentRunId, controllerId)
        .flatMapT: response =>
          import response.subagentRunId
          journal.persist: state =>
            state.idToSubagentItemState.get(subagentId)
              .exists(_.subagentRunId.nonEmpty).thenVector:
                subagentId <-: SubagentRestarted
              .appended:
                subagentId <-: SubagentDedicated(subagentRunId, Some(currentPlatformInfo()))
          .rightAs(())

  def startObserving: IO[Unit] =
    journal.aggregate.map:
      _.idToSubagentItemState(subagentId).eventId
    .flatMap: eventId =>
      // After a fail-over or switch-over, the Director which has been active before may not
      // have detached all processed Orders.
      detachProcessedOrders(eventId) *>
        releaseEvents(eventId) *>
        observeEvents(eventId)
          .startAndForget

  private def observeEvents(eventId: EventId): IO[Unit] =
    logger.debugStream("observeEvents", eventId):
      subagent.journal.eventWatch
        .stream(EventRequest.singleClass[Event](after = eventId, timeout = None))
        .through:
          eventHandler.pipe(bufferSize = None/*unlimited for local Subagent*/)
        // TODO? Don't cancel ongoing operations above, which may not be ready for cancellation
        .interruptWhenF(untilServiceStopRequested)
    .compile.drain

  private val eventHandler =
    SubagentEventHandler(
      subagentId, journal,
      eventDelay = subagentConf.eventBufferDelay,
      onOrderProcessed,
      // We have no handling for orderId. Each call is a ReleaseEvents command, and releasing an
      // older EventId after a newer one fails with UnknownEventId. The call without OrderId
      // releases the last EventId of the chunk, which covers all Orders.
      releaseEvents = (stampedKeyedEvents, lastEventId) =>
        IO.whenA(stampedKeyedEvents.exists(_.value.event.isInstanceOf[OrderProcessed])):
          detachProcessedOrders(lastEventId)
        *>
          releaseEvents(lastEventId)
    ):
      case stamped @ Stamped(_, _, KeyedEvent(NoKey, SubagentEvent.SubagentShutdown)) =>
        IO.pure:
          Some(stamped.copy(value = subagentId <-: SubagentItemStateEvent.SubagentShutdown))
            -> whenSubagentShutdown.complete(()).void

  def serverMeteringScope(): Option[ServerMeteringLiveScope.type] =
    Some(ServerMeteringLiveScope)

  def stopWorkflowJobs(workflow: Workflow) =
    IO.defer:
      subagent.checkedDedicatedSubagent.toOption.foldMapM:
        _.stopWorkflowJobs(workflow)

  def tryShutdownForRemoval: IO[Unit] =
    IO.raiseError:
      new RuntimeException("tryShutdownForRemoval: The local Subagent cannot be shut down")

  /** Continue a recovered processing Order. */
  def recoverOrderProcessing(order: Order[Order.Processing]) =
    if wasRemoteAndDedicatedBeforeFailover then
      // The Order may have not yet been started (only OrderProcessingStarted emitted)
      // idempotent operation:
      startOrderProcessing(order, timeoutAt = order.state.timeoutAt)
    else
      emitOrderProcessLostAfterRestart(order)
        .map(_.orThrow)
        .start
        .map(Right(_))

  def startOrderProcessing(order: Order[Order.Processing], timeoutAt: Option[Timestamp])
  : IO[Checked[FiberIO[OrderProcessed]]] =
    logger.traceIO("startOrderProcessing", order.id):
      requireServiceIsNotStopping.flatMap:
        case Left(problem) =>
          persistOrderProcessed(order.id, OrderOutcome.processLostUnchecked(problem))

        case Right(()) =>
          attachItemsForOrder(order).flatMap:
            case Left(problem) =>
              logger.error(s"attachItemsForOrder ${order.id}: $problem")
              persistOrderProcessed(order.id, OrderOutcome.Disrupted(problem))

            case Right(()) =>
              startProcessingOrder2(order, timeoutAt)
                .recoverFromProblemWith:
                  case problem: SubagentIsShuttingDownProblem =>
                    persistOrderProcessed(order.id, OrderOutcome.processLostUnchecked(problem))
                  case problem =>
                    persistOrderProcessed(order.id, OrderOutcome.Failed.fromProblem(problem))

  private def persistOrderProcessed(orderId: OrderId, outcome: OrderOutcome.NotSucceeded)
  : IO[Checked[FiberIO[OrderProcessed]]] =
    journal.persistOne:
      orderId <-: OrderProcessed(outcome)
    .flatMapT: (stamped, _) =>
      IO.pure(stamped.value.event)
        .start
        .map(Right(_))

  private def attachItemsForOrder(order: Order[Order.Processing]): IO[Checked[Unit]] =
    signableItemsForOrderProcessing(order.workflowPosition).flatMapT: signedItems =>
      // An already attached Item needs no AttachSignedItem command
      subagent.journal.aggregate.flatMap: subagentState =>
        signedItems.filterNot: signed =>
          subagentState.keyToItem.get(signed.value.key).exists: attached =>
            (attached eq signed.value) || attached == signed.value
        .foldMapM: signedItem =>
          executeCommand:
            AttachSignedItem(signedItem)
          .rightAs(())

  private def startProcessingOrder2(
    order: Order[Order.Processing], timeoutAt: Option[Timestamp])
  : IO[Checked[FiberIO[OrderProcessed]]] =
    orderToDeferred.insert(order.id, Deferred.unsafe)
      // OrderProcessed event will fulfill and remove the Deferred
      .flatMapT: deferred =>
        orderToExecuteDefaultArguments(order)
          .flatMapT: defaultArguments =>
            subagent.startOrderProcess(order, defaultArguments, timeoutAt)
          .catchIntoChecked
          .recoverFromProblemWith: problem =>
            logger.trace(s"💥 startProcessingOrder2: $problem")
            startProcessingOrderFailed(order, problem)
              .map(Right(_))
          .productR:
            // Now wait for OrderProcessed event fulfilling Deferred
            deferred.get.start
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
          case _ =>
            OrderProcessed(OrderOutcome.Disrupted(problem))

        journal.persist(order.id <-: orderProcessed)
          .orThrow
          .productR:
            deferred.complete(orderProcessed).void
          .startAndForget

  def shutdownSubagent(cmd: SubagentCommand.ShutDown, meta: CommandMeta): IO[ProgramTermination] =
    subagent.shutdown(cmd, meta) <*
      waitForSubagentShutDownEvent

  private def waitForSubagentShutDownEvent: IO[Unit] =
    logger.debugIO:
      whenSubagentShutdown.get.logWhenMethodTakesLonger

  def killProcess(orderId: OrderId, signal: ProcessSignal): IO[Unit] =
    subagent.killProcess(orderId, signal)
      // TODO Stop postQueuedCommand loop for this OrderId
      .handleProblem: problem =>
        logger.error(s"killProcess $orderId => $problem")

  /** After OrderProcessed, terminate the StartOrderProcess idempotency detection. */
  private def detachProcessedOrders(untilEventId: EventId): IO[Unit] =
    executeCommand:
      SubagentCommand.DetachProcessedOrders(untilEventId)
    .rightAs(())
    .orThrow

  private def releaseEvents(eventId: EventId): IO[Unit] =
    executeCommand:
      SubagentCommand.ReleaseEvents(eventId)
    .rightAs(())
    .orThrow

  private def executeCommand(cmd: SubagentCommand): IO[Checked[SubagentCommand.Response]] =
    api.executeSubagentCommand(Numbered(0, cmd))

  override def toString =
    s"LocalSubagentDriver(${subagentItem.pathRev})"


object LocalSubagentDriver:

  private[director] def service[S <: SubagentDirectorState[S]](
    subagentItem: SubagentItem,
    subagent: Subagent,
    journal: Journal[S],
    controllerId: ControllerId,
    subagentConf: SubagentConf)
  : ResourceIO[LocalSubagentDriver[S]] =
    Service.resource:
      LocalSubagentDriver(subagentItem, subagent, journal, controllerId, subagentConf)
