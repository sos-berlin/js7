package js7.controller.agent

import cats.effect.unsafe.IORuntime
import cats.effect.{FiberIO, IO, Resource, ResourceIO}
import cats.syntax.option.*
import cats.syntax.traverse.*
import com.typesafe.config.ConfigUtil
import js7.agent.client.AgentClient
import js7.agent.data.commands.AgentCommand
import js7.agent.data.commands.AgentCommand.DedicateAgentDirector
import js7.base.auth.{Admission, UserAndPassword}
import js7.base.catsutils.CatsEffectExtensions.*
import js7.base.catsutils.CatsExtensions.flatMapSome
import js7.base.configutils.Configs.ConvertibleConfig
import js7.base.crypt.Signed
import js7.base.generic.{Completed, SecretString}
import js7.base.log.Logger
import js7.base.log.Logger.syntax.*
import js7.base.monixlike.MonixLikeExtensions.raceMerge
import js7.base.monixutils.AsyncVariable
import js7.base.problem.Checked.*
import js7.base.problem.Problems.InvalidSessionTokenProblem
import js7.base.problem.{Checked, Problem}
import js7.base.service.Service
import js7.base.time.ScalaTime.*
import js7.base.utils.Assertions.assertThat
import js7.base.utils.Atomic.extensions.*
import js7.base.utils.CatsUtils.syntax.logWhenItTakesLonger
import js7.base.utils.CatsUtils.{Nel, pureFiberIO}
import js7.base.utils.Nulls.nonNull
import js7.base.utils.ScalaUtils.syntax.*
import js7.base.utils.{AsyncLock, Atomic, MutableAllocated}
import js7.base.web.Uri
import js7.cluster.watch.ClusterWatchService
import js7.cluster.watch.api.ActiveClusterNodeSelector
import js7.common.http.{PekkoHttpClient, RecouplingStreamReader}
import js7.controller.agent.AgentDriver.*
import js7.controller.agent.CommandQueue.QueueableResponse
import js7.controller.agent.DirectorDriver.DirectorDriverStoppedProblem
import js7.controller.configuration.ControllerConfiguration
import js7.data.agent.AgentRefStateEvent.{AgentClusterWatchConfirmationRequired, AgentClusterWatchManuallyConfirmed, AgentCouplingFailed, AgentDedicated}
import js7.data.agent.Problems.AgentNotDedicatedProblem
import js7.data.agent.{AgentPath, AgentRef, AgentRefState, AgentRunId}
import js7.data.cluster.ClusterState.HasNodes
import js7.data.cluster.ClusterWatchProblems.ClusterNodeLostEventNotConfirmedProblem
import js7.data.cluster.{ClusterWatchId, Confirmer}
import js7.data.controller.{ControllerRunId, ControllerState}
import js7.data.event.{AnyKeyedEvent, EventId, KeyedEvent, Stamped}
import js7.data.item.ItemAttachedState.{Attachable, Attached}
import js7.data.item.{InventoryItemKey, ItemAttachedState, SignableItem, UnsignedItem, UnsignedSimpleItemPath}
import js7.data.node.NodeId
import js7.data.order.OrderEvent.{OrderAttachedToAgent, OrderDetached}
import js7.data.order.{Order, OrderId, OrderMark}
import js7.data.subagent.SubagentId
import js7.journal.Journal
import org.apache.pekko.actor.ActorSystem

final class AgentDriver private(
  initialAgentRef: AgentRef,
  initialEventId: EventId,
  adoptEvents: (AgentRunId, Seq[Stamped[AnyKeyedEvent]]) => IO[Option[EventId]],
  onOrderMarked: Map[OrderId, OrderMark] => IO[Unit],
  journal: Journal[ControllerState],
  conf: AgentDriverConfiguration,
  controllerConfiguration: ControllerConfiguration,
  actorSystem: ActorSystem)
  (using IORuntime)
extends Service.StoppableByRequest:
  agentDriver =>

  import controllerConfiguration.controllerId

  private val agentPath = initialAgentRef.path
  private val logger = Logger.withPrefix[this.type](agentPath.string)
  private val clusterWatchId = ClusterWatchId(
    controllerId.string + "/" +
      controllerConfiguration.clusterConf.ownId.string + "/" +
      agentPath.string)

  private var lastAgentRunId = none[AgentRunId] // Keep AgentRunId after ItemDeleted to allow reset
  private var isTerminating = false
  private val sessionNumber = Atomic(0) // Do we still need this ???
  @volatile private var lastCouplingFailed: Option[AgentCouplingFailed] = None
  private var noJournal = false
  private val clusterWatchAllocated = MutableAllocated[ClusterWatchService]
  private val directorDriverAllocated = MutableAllocated[DirectorDriver]
  private var clusterState: Option[HasNodes] = None
  private val startDirectorDriverFiber = AsyncVariable(pureFiberIO[Unit](()))
  /** The Director URIs used by the last started DirectorDriver. */
  @volatile private var directorDriverUris: Option[Nel[Uri]] = None
  /** The Director URIs and requireFailoverConfirmation used by the last started ClusterWatch. */
  @volatile private var clusterWatchSettings: Option[(Nel[Uri], Boolean)] = None

  private object state:
    val lock = AsyncLock()
    var directors: Seq[SubagentId] = initialAgentRef.directors
    var adoptedEventId = initialEventId
    var releaseEventsCancelable: Option[FiberIO[Unit]] = None
    var delayNextReleaseEvents = false

  private def onCouplingFailed(problem: Problem): IO[Boolean] =
    IO.defer {
      // TODO Differentiate between the two Directors
      //  Lesser problem when the active one is reachable.
      val agentCouplingFailed = AgentCouplingFailed(problem)
      if lastCouplingFailed contains agentCouplingFailed then
        logger.debug(s"Coupling failed: $problem")
        IO.unit
      else
        lastCouplingFailed = Some(agentCouplingFailed)
        if agentCouplingFailed.problem is InvalidSessionTokenProblem then
          logger.debug(s"Coupling failed: $problem")
          IO.unit
        else
          logger.warn(s"Coupling failed: $problem")
          for t <- problem.throwableOption if PekkoHttpClient.hasRelevantStackTrace(t) do
            logger.debug(s"Coupling failed: $problem", t)
          IO.unlessA(noJournal)(
            journal.persist(agentPath <-: agentCouplingFailed)
              .map(_.orThrow))
    } *>
      IO(!isTerminating)

  private def onCoupled(attachedOrderIds: Set[OrderId]): IO[Unit] =
    IO.defer:
      assertThat(nonNull(attachedOrderIds))
      sessionNumber += 1
      state
        .lock.lock(IO {
          lastCouplingFailed = None
          state.delayNextReleaseEvents = false
        })
        .*>(commandQueue.onCoupled(attachedOrderIds))
        .<*(attachAttachables)
        .as(Completed)

  // TODO For v2.6 inserted, but maybe duplicate
  private def attachAttachables: IO[Unit] =
    journal.aggregate.map: controllerState =>
      controllerState
        .itemToAgentToAttachedState.view
        .flatMap: (itemKey, agentPathToAttachedState) =>
          agentPathToAttachedState.get(agentPath)
            .collect:
              case ItemAttachedState.Attachable => itemKey
            .flatMap:
              controllerState.keyToItem.get
            .collect:
              case item: UnsignedItem => Queueable.AttachUnsignedItem(item)
              //??? case signedItem: SignableItem => Queueable.AttachSignedItem(signedItem)
    .flatMap: queuables =>
      commandQueue.enqueue(queuables)
    .*>(commandQueue.maybeStartSending)

  private def onDecoupled =
    IO.defer:
      sessionNumber += 1
      commandQueue.onDecoupled()

  private object commandQueue extends CommandQueue(
    agentPath,
    batchSize = conf.commandBatchSize,
    conf.commandErrorDelay):

    protected def commandParallelism = conf.commandParallelism

    protected def executeCommand(command: AgentCommand.Batch) =
      executeCommandDirectly(command)

    protected def asyncOnBatchSucceeded(queueableResponses: Seq[QueueableResponse]) =
      IO.defer:
        lastCouplingFailed = None
        handleBatchSucceeded(queueableResponses)
          .flatMap: succeededInputs =>
            val markedOrders = succeededInputs.view
              .collect { case o: Queueable.MarkOrder => o.orderId -> o.mark }
              .toMap
            IO
              .whenA(markedOrders.nonEmpty):
                onOrderMarked(markedOrders)
              .*>(IO.defer:
                val releaseEvents = succeededInputs.collect:
                  case o: Queueable.ReleaseEventsQueueable => o
                IO.whenA(releaseEvents.nonEmpty):
                  state.releaseEventsCancelable
                    .traverse(_.cancel)
                    .*>(IO:
                      state.releaseEventsCancelable = None))

    protected def asyncOnBatchFailed(queueables: Vector[Queueable], problem: Problem) =
      onBatchFailed(queueables, problem) *>
        IO.whenA(
          !problem.isInstanceOf[DirectorDriverStoppedProblem]
            && problem != DirectorDriverNotAllocatedProblem // DirectorDriver is being (re)started
            && !isTerminating
        ):
          startAndForgetDirectorDriver

    private def onBatchFailed(queueables: Seq[Queueable], problem: Problem): IO[Unit] =
      IO.defer:
        val msg = s"Command batch ${
          queueables.view.map(_.getClass.simpleScalaName).mkStringLimited(3)} failed: $problem"
        problem match
          case DecoupledProblem | DirectorDriverNotAllocatedProblem =>
            logger.debug(msg)
            commandQueue.handleBatchFailed(queueables, delay = false)
          case RecouplingStreamReader.TerminatedProblem =>
            logger.debug(msg)
            commandQueue.handleBatchFailed(queueables, delay = true)
          case _ =>
            logger.warn(msg)
            commandQueue.handleBatchFailed(queueables, delay = true)
  end commandQueue

  protected def startService =
    runService:
      startNewClusterWatch
        .*>(startAndForgetDirectorDriver)
        .*>(untilServiceStopRequested)
        .guarantee:
          state.releaseEventsCancelable.traverse(_.cancel).void
        .guarantee(directorDriverAllocated.releaseFinally)
        .guarantee(clusterWatchAllocated.releaseFinally)

  def send(queueable: Queueable): IO[Unit] =
    send(queueable :: Nil)

  def send(queueables: Iterable[Queueable]): IO[Unit] =
    IO.defer:
      if isTerminating then
        IO.raiseError(new IllegalStateException(s"$agentDriver is terminating"))
      else
        commandQueue.enqueue(queueables)
          .flatMap: ok =>
            IO.whenA(ok)(IO
              .race(
                untilServiceStopRequested,
                IO.sleep(conf.commandBatchDelay)/*TODO Set timer only for the first send*/)
              .flatMap:
                case Left(()) => IO.unit // stop requested
                case Right(()) => commandQueue.maybeStartSending
              .handleError(t => logger.error(
                s"send(${queueables.map(_.toShortString)}) => ${t.toStringWithCauses}", t))
              .raceMerge(untilServiceStopRequested)
              .startAndForget)

  def executeCommandDirectly(command: AgentCommand): IO[Checked[command.Response]] =
    logger.traceIO:
      IO.defer:
        val expectedSessionNumber = sessionNumber.get()
        directorDriverAllocated.get.flatMap:
          case None =>
            // DirectorDriver is being (re)started.
            // The CommandQueue should have been decoupled, but we may have raced with it.
            IO.left(DirectorDriverNotAllocatedProblem)
          case Some(directorDriver) =>
            // Fail on recoupling,
            // later read restarted Agent's attached OrderIds before issuing again AttachOrder
            if sessionNumber.get() != expectedSessionNumber then
              IO.left(DecoupledProblem)
            else
              directorDriver.executeCommand(command, mustBeCoupled = true)

  def changeAgentRef(agentRef: AgentRef): IO[Unit] =
    logger.traceIO("changeAgentRef", agentRef):
      state.lock.lock(IO {
        state.directors = agentRef.directors
      }) *>
        // TODO Handle Cluster node URI change or forbid this
        directorUris.flatMap: uris =>
          val clusterWatchSettingsChanged =
            !clusterWatchSettings.contains(uris -> agentRef.requireFailoverConfirmation)
          val urisChanged = !directorDriverUris.contains(uris)
          IO.whenA(clusterWatchSettingsChanged):
            startNewClusterWatch
          .*>(IO.whenA(urisChanged):
            startAndForgetDirectorDriver)

  def resetAgentAndStop: IO[Unit] =
    terminate_(reset = true)

  def stop(noJournal: Boolean = false): IO[Unit] =
    terminate_(noJournal = noJournal)

  private def terminate_(noJournal: Boolean = false, reset: Boolean = false): IO[Unit] =
    logger.traceIO("terminate",
      (noJournal ? "noJournal") ++ (reset ? "reset").mkString(" ")):
      IO.defer:
        this.noJournal |= noJournal
        // Wait until all pending Agent commands are responded, and do not accept further commands
        IO.unlessA(isTerminating):
          IO.defer:
            isTerminating = true
            IO.whenA(reset)(IO.defer:
              lastAgentRunId.fold(IO.unit): agentRunId =>
                // Required only for ItemDeleted, redundant for ResetAgent
                resetAgent(Some(agentRunId)).handleProblem: problem =>
                  logger.warn(s"Failed to reset Agent: $problem"))
      .productR:
        stopService

  def reset(force: Boolean): IO[Checked[Unit]] =
    if force then
      resetAgent(None)
    else
      maybeAgentRunId.flatMap:
        case None => IO.left(AgentNotDedicatedProblem /*Nothing to reset*/)
        case Some(agentRunId) =>
          resetAgent(Some(agentRunId))

  private def resetAgent(agentRunId: Option[AgentRunId]): IO[Checked[Unit]] =
    logger.traceIO:
      directorDriverAllocated.get
        .flatMap:
          _.fold(IO.right(())):
            _.resetAgentAndStop(agentRunId) // Stops the directorDriver, too
        .flatTap: _ =>
          stopService

  private def onEventsFetched(stampedEvents: Seq[Stamped[AnyKeyedEvent]]): IO[Unit] =
    assertThat(stampedEvents.nonEmpty)
    commandQueue.onOrdersAttached:
      stampedEvents.collect:
        case Stamped(_, _, KeyedEvent(orderId: OrderId, _: OrderAttachedToAgent)) => orderId
    .productR:
      commandQueue.onOrdersDetached:
        stampedEvents.view.collect:
          case Stamped(_, _, KeyedEvent(orderId: OrderId, OrderDetached)) => orderId
    .productR:
      maybeAgentRunId.flatMap:
        case None => IO.raiseError_(new IllegalStateException(
          s"onEventsFetched $agentPath: Missing AgentRef or AgentRunId"))
        case Some(agentRunId) => IO.pure(agentRunId)
    .flatMap: agentRunId =>
      adoptEvents(agentRunId, stampedEvents)
    .flatMapSome:
      releaseAdoptedEvents
    .void
    .handleError: t =>
      logger.error(
        s"$agentDriver.onEventsFetched => ${t.toStringWithCauses}", t.nullIfNoStackTrace)
    .logWhenItTakesLonger(s"$agentDriver.onEventsFetched")

  private def releaseAdoptedEvents(adoptedEventId: EventId): IO[Unit] =
    state.lock.lock:
      IO.defer:
        state.adoptedEventId = adoptedEventId
        IO.whenA(state.releaseEventsCancelable.isEmpty):
          state.delayNextReleaseEvents = true
          IO.sleep(if state.delayNextReleaseEvents then conf.releaseEventsPeriod else ZeroDuration)
            .flatMap: _ =>
              IO.unlessA(isTerminating):
                commandQueue
                  .enqueue(Queueable.ReleaseEventsQueueable(state.adoptedEventId)).void
                  .handleError: t =>
                    logger.error(t.toStringWithCauses, t)
            .startAndLogError.flatMap: fiber =>
              IO:
                state.releaseEventsCancelable = Some(fiber)

  private def dedicateAgentIfNeeded(directorDriver: DirectorDriver)
  : IO[Checked[(AgentRunId, EventId)]] =
    logger.traceIO:
      IO.defer:
        checkedAgentRefState.flatMapT: agentRefState =>
          import agentRefState.agentRef.directors
          agentRefState.agentRunId match
            case Some(agentRunId) => IO.right(agentRunId -> state.adoptedEventId)
            case None =>
              directorDriver.executeCommand:
                val controllerRunId = ControllerRunId(journal.journalId)
                DedicateAgentDirector(agentPath, directors, controllerId, controllerRunId)
              .flatMapT: response =>
                import response.{agentEventId, agentRunId}
                (if noJournal then
                  IO.right(())
                else
                  journal.persist:
                    agentPath <-: AgentDedicated(agentRunId, Some(agentEventId))
                  .flatMapT: _ =>
                    lastAgentRunId = Some(agentRunId)
                    reattachSomeItems().map(Right(_))
                ).rightAs(agentRunId -> agentEventId)

  private def reattachSomeItems(): IO[Unit] =
    journal.aggregate.map: controllerState =>
      controllerState
        .itemToAgentToAttachedState
        .toVector
        .flatMap:
          case (itemPath: UnsignedSimpleItemPath, agentToAttachedState)
            if itemPath.isInstanceOf[AgentPath] || itemPath.isInstanceOf[SubagentId] =>
            // After Agent Reset, re-attach AgentRef and SubagentItems
            controllerState.pathToUnsignedSimpleItem.get(itemPath).flatMap: item =>
              agentToAttachedState.get(agentPath).map(item -> _)
          case _ => Nil
        .collect:
          case (item, Attachable) =>
            Queueable.AttachUnsignedItem(item)

          case (item, Attached(rev)) if item.itemRevision == rev =>
            Queueable.AttachUnsignedItem(item)
    .flatMap: queueables =>
      send(queueables)

  private def startNewClusterWatch: IO[Unit] =
    logger.debugIO(
      clusterWatchAllocated.acquire(clusterWatchResource).void)

  // Test only
  def clusterWatchService: IO[Checked[ClusterWatchService]] =
    clusterWatchAllocated.checked

  def confirmClusterNodeLoss(lostNodeId: NodeId, confirmer: Confirmer): IO[Checked[Unit]] =
    clusterWatchAllocated.checked
      .flatMapT(_.manuallyConfirmNodeLoss(lostNodeId, confirmer))

  private def startAndForgetDirectorDriver(implicit src: sourcecode.Enclosing): IO[Unit] =
    startDirectorDriverFiber
      .update: fiber =>
        fiber.cancel *>
          startNewDirectorDriverRetrying.start
      .void

  /** Retries after an error, because the CommandQueue is decoupled while
    * no DirectorDriver is allocated and would not trigger a restart. */
  private def startNewDirectorDriverRetrying(using src: sourcecode.Enclosing): IO[Unit] =
    // lastError: to log a repeated error only once with stack trace
    def loop(lastError: Option[String]): IO[Unit] =
      startNewDirectorDriver
        .flatMap: _ =>
          IO.whenA(lastError.isDefined):
            IO(logger.info(s"${src.value} startDirectorDriver succeeded after error"))
        .handleErrorWith:
          case t: directorDriverAllocated.AcquisitionCanceledException =>
            IO(logger.debug(s"${src.value} startDirectorDriver => ${t.toStringWithCauses}"))
          case t =>
            IO.defer:
              val error = t.toStringWithCauses
              val msg = s"${src.value} startDirectorDriver => $error"
              if lastError.contains(error) then
                logger.debug(s"💥 $msg")
              else
                logger.error(msg, t)
              IO.unlessA(isTerminating):
                IO.sleep(conf.commandErrorDelay) *>
                  IO.unlessA(isTerminating):
                    loop(Some(error))

    loop(lastError = None)
      .raceMerge(untilServiceStopRequested)

  private def startNewDirectorDriver: IO[Unit] =
    logger.debugIO:
      directorDriverAllocated.acquire(directorDriverResource).void

  private def directorDriverResource: ResourceIO[DirectorDriver] =
    logger.traceResource:
      for
        uris <- Resource.eval(directorUris)
        _ <- Resource.eval(IO:
          directorDriverUris = Some(uris))
        client <- activeClientResource(uris)
        afterEventId <- Resource.eval(agentRefState.map(_.eventId))
        directorDriver <- DirectorDriver.service(
          agentDriver, agentPath, afterEventId,
          client,
          dedicateAgentIfNeeded, onCouplingFailed, onCoupled, onDecoupled,
          onEventsFetched,
          journal, conf)
        // Released first: stop the CommandQueue from sending while there is no DirectorDriver.
        // The new DirectorDriver's onCoupled lets the CommandQueue continue.
        _ <- Resource.onFinalize(onDecoupled)
      yield
        directorDriver

  private def clusterWatchResource: ResourceIO[ClusterWatchService] =
    for
      requireFailoverConfirmation <- Resource.eval:
        journal.aggregate.map(_.keyToItem(AgentRef)(agentPath).requireFailoverConfirmation)
      uris <- Resource.eval(directorUris)
      _ <- Resource.eval(IO:
        clusterWatchSettings = Some(uris -> requireFailoverConfirmation))
      clients <- clientsResource(uris)
      clusterWatchService <- ClusterWatchService.service(
        clusterWatchId,
        Resource.eval(IO.pure(clients)),
        controllerConfiguration.config,
        label = agentPath.toString,
        onClusterStateChanged = onClusterStateChanged,
        onNodeLossEventConfirmRequired = onNodeLossEventConfirmRequired,
        requireFailoverConfirmation = requireFailoverConfirmation)
    yield
      clusterWatchService

  private def onClusterStateChanged(hasNodes: HasNodes): Unit =
    if !clusterState.contains(hasNodes) then
      logger.info(hasNodes.toShortString)
      val activeNodeChanged = clusterState.forall(_.activeId != hasNodes.activeId)
      clusterState = Some(hasNodes)
      if activeNodeChanged then
        startAndForgetDirectorDriver
          .unsafeRunAndForget() // ???

  private def onNodeLossEventConfirmRequired(maybeProblem: Option[ClusterNodeLostEventNotConfirmedProblem])
  : IO[Unit] =
    journal.persist:
      _.keyTo(AgentRefState).checked(agentPath)
        .map(_.nodeToLossNotConfirmedProblem)
        .map: nodeToLossNotConfirmedProblem =>
          maybeProblem match
            case Some(problem: ClusterNodeLostEventNotConfirmedProblem) =>
              (!nodeToLossNotConfirmedProblem.get(problem.fromNodeId).contains(problem))
                .thenList:
                  agentPath <-: AgentClusterWatchConfirmationRequired(problem)
            case None =>
              nodeToLossNotConfirmedProblem.nonEmpty.thenList:
                agentPath <-: AgentClusterWatchManuallyConfirmed
    .rightAs(())
    .handleProblem: problem =>
      logger.error(s"onNodeLossEventConfirmRequired: $problem")

  private def activeClientResource(uris: Nel[Uri]): ResourceIO[AgentClient] =
    ActiveClusterNodeSelector.selectActiveNodeApi(
      clientsResource(uris),
      conf.recouplingStreamReader.delayConf,
      onCouplingError = onCouplingFailed(_).void,
      clusterName = agentPath.toString)

  private def directorUris: IO[Nel[Uri]] =
    journal.aggregate.map:
      _.agentToDirectorUris(agentPath)
        .orThrow /*AgentRef and SubagentItems must exist !!!*/

  private def clientsResource(uris: Nel[Uri]): ResourceIO[Nel[AgentClient]] =
    uris.traverse:
      clientResource

  private def clientResource(uri: Uri): ResourceIO[AgentClient] =
    val agentUserAndPassword = controllerConfiguration.config
      .optionAs[SecretString]("js7.auth.agents." + ConfigUtil.joinPath(agentPath.string))
      .map(password => UserAndPassword(controllerId.unsafeUserId, password))
    AgentClient.resource(
      Admission(uri, agentUserAndPassword),
      label = agentPath.toString,
      controllerConfiguration.sslContextProvider)(using actorSystem)

  private def maybeAgentRunId: IO[Option[AgentRunId]] =
    maybeAgentRefState.map(_.flatMap(_.agentRunId))

  private def agentRefState: IO[AgentRefState] =
    journal.aggregate.map(_.keyTo(AgentRefState)(agentPath))

  private def checkedAgentRefState: IO[Checked[AgentRefState]] =
    journal.aggregate.map(_.keyTo(AgentRefState).checked(agentPath))

  private def maybeAgentRefState: IO[Option[AgentRefState]] =
    journal.aggregate.map(_.keyTo(AgentRefState).get(agentPath))

  override def toString = s"AgentDriver($agentPath)"


private[controller] object AgentDriver:

  def service(
    agentRef: AgentRef, eventId: EventId,
    adoptEvents: (AgentRunId, Seq[Stamped[AnyKeyedEvent]]) => IO[Option[EventId]],
    onOrderMarked: Map[OrderId, OrderMark] => IO[Unit],
    journal: Journal[ControllerState],
    agentDriverConf: AgentDriverConfiguration,
    controllerConf: ControllerConfiguration,
    actorSystem: ActorSystem)
    (using IORuntime)
  : ResourceIO[AgentDriver] =
    Service.resource:
      new AgentDriver(
        agentRef, eventId,
        adoptEvents, onOrderMarked,
        journal, agentDriverConf, controllerConf, actorSystem)


  sealed trait Queueable:
    def toShortString: String =
      toString

  object Queueable:
    final case class AttachUnsignedItem(item: UnsignedItem)
    extends Queueable

    final case class AttachSignedItem(signed: Signed[SignableItem])
    extends Queueable

    final case class DetachItem(key: InventoryItemKey)
    extends Queueable

    final case class AttachOrder(order: Order[Order.IsFreshOrReady], agentPath: AgentPath)
    extends Queueable:
      override def hashCode: Int = order.id.hashCode

      def orderId: OrderId = order.id

      override def toShortString =
        s"AttachOrder($orderId, ${order.workflowPosition}, ${order.state.getClass.simpleScalaName})"

    final case class DetachOrder(orderId: OrderId) extends Queueable

    final case class MarkOrder(orderId: OrderId, mark: OrderMark) extends Queueable

    private[agent] final case class ReleaseEventsQueueable(agentEventId: EventId) extends Queueable

    final case class ResetSubagent(subagentId: SubagentId, force: Boolean) extends Queueable


  private[agent] val DecoupledProblem = Problem.pure("Agent is not coupled")
  private[agent] val DirectorDriverNotAllocatedProblem =
    Problem.pure("DirectorDriver is being started")
