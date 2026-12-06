package js7.subagent

import cats.effect.unsafe.IORuntime
import cats.effect.{Deferred, FiberIO, IO, Ref, Resource, ResourceIO}
import cats.syntax.all.*
import fs2.concurrent.SignallingRef
import js7.base.catsutils.CatsEffectExtensions.{joinStd, left, onErrorOrCancel, raceMerge, right}
import js7.base.catsutils.CatsExtensions.{flatMapSome, orThrow}
import js7.base.io.process.ProcessSignal.SIGKILL
import js7.base.io.process.{ProcessSignal, StdoutOrStderr}
import js7.base.log.LogLevel.Warn
import js7.base.log.Logger.syntax.*
import js7.base.log.{BlockingSymbol, Logger}
import js7.base.monixutils.AsyncMap
import js7.base.problem.Checked.*
import js7.base.problem.{Checked, Problem, ProblemException}
import js7.base.service.Service
import js7.base.time.ScalaTime.*
import js7.base.time.Timestamp
import js7.base.utils.CatsUtils.syntax.logWhenItTakesLonger
import js7.base.utils.ScalaUtils.syntax.*
import js7.base.utils.{AtomicStopper, Delayer}
import js7.data.agent.{AgentPath, AgentRunId}
import js7.data.controller.ControllerId
import js7.data.event.{Event, EventId, KeyedEvent, MaybeTsKeyedEvent, Stamped}
import js7.data.job.{JobConf, JobKey}
import js7.data.order.OrderEvent.{OrderProcessed, OrderStdWritten}
import js7.data.order.{Order, OrderId, OrderOutcome}
import js7.data.subagent.Problems.{SubagentIdMismatchProblem, SubagentIsShuttingDownProblem, SubagentRunIdMismatchProblem, SubagentShutDownBeforeProcessStartProblem}
import js7.data.subagent.SubagentCommand.CoupleDirector
import js7.data.subagent.SubagentEvent.{SubagentShutdown, SubagentShutdownStarted}
import js7.data.subagent.{SubagentId, SubagentRunId, SubagentState}
import js7.data.value.expression.Expression
import js7.data.value.expression.scopes.FileValueState
import js7.data.workflow.Workflow
import js7.data.workflow.instructions.executable.WorkflowJob
import js7.data.workflow.position.WorkflowPosition
import js7.journal.memory.MemoryJournal
import js7.journal.{CommitOptions, Persisted}
import js7.launcher.StdObservers
import js7.launcher.StdObservers.OutErrToSink
import js7.launcher.configuration.JobLauncherConf
import js7.launcher.internal.JobLauncher
import js7.subagent.DedicatedSubagent.*
import js7.subagent.OutErrStatistics
import js7.subagent.configuration.SubagentConf
import js7.subagent.job.JobDriver
import scala.collection.mutable
import scala.concurrent.duration.{Deadline, FiniteDuration}
import scala.util.control.NoStackTrace

private final class DedicatedSubagent private(
  val subagentId: SubagentId,
  val subagentRunId: SubagentRunId,
  val commandExecutor: SubagentCommandExecutor,
  val journal: MemoryJournal[SubagentState],
  val agentPath: AgentPath,
  val agentRunId: AgentRunId,
  val controllerId: ControllerId,
  jobLauncherConf: JobLauncherConf,
  subagentConf: SubagentConf,
  persistedQueue: PersistedQueue,
  fileValueState: FileValueState)
  (using ioRuntime: IORuntime)
extends Service.StoppableByRequest:
  protected type S = SubagentState

  private val jobKeyToJobDriver = AsyncMap[JobKey, JobDriver]
  private val orderIdToJobDriver = AsyncMap.stoppable[OrderId, JobDriver]()
  private val orderToProcessing = AsyncMap.stoppable[OrderId, Processing]()
  /** COMPATIBLE with v2.9.1: A Director v2.9.1 detaches processed Orders with ReleaseEvents. */
  @volatile private var releaseEventsDetaches = true
  private val stopParams = Ref.unsafe[IO, StopParams](StopParams())
  //private val director = AsyncVariable(none[Allocated[IO, DirectorRegisterable]])
  private var _isUsed = false
  @volatile private var _shuttingDown = false

  def isUsed: Boolean =
    _isUsed || isShuttingDown

  def isShuttingDown: Boolean =
    _shuttingDown

  def stop(signal: Option[ProcessSignal], dropEventsAfter: Option[FiniteDuration])
  : IO[Unit] =
    stopParams.set(StopParams(signal, dropEventsAfter)) *>
      stopService

  protected def startService =
    runService:
      untilServiceStopRequested.guarantee:
        release

  private def release: IO[Unit] =
    IO.defer:
      _shuttingDown = true
      stopParams.get.flatMap: stopParams =>
        stopParams.dropEventsAfter.fold(IO.unit):
          journal.dropEvents.delayBy
      .background.surround:
        journal.persist:
          SubagentShutdownStarted
        .ignoreProblem(Warn)
        .productR:
          stopParams.get.flatMap:
            stopAllOrders
        .productR:
          journal.persist:
            SubagentShutdown
          .orThrow
        .void

  private def stopAllOrders(stopParams: StopParams): IO[Unit] =
    logWhileStopping:
      import stopParams.signal
      orderIdToJobDriver.stop.both:
        signal.foldMapM:
          killAndStopAllJobs
      .productR:
        orderToProcessing.initiateStopWithProblem(SubagentIsShuttingDownProblem)
      .productR:
        awaitOrderAcknowledgements *>
          // Await process termination and DetachProcessedOrders (or ReleaseEvents) commands
          orderToProcessing.whenStopped
            .logWhenItTakesLonger("Director-acknowledged Order processes")

  private def logWhileStopping(body: IO[Unit]): IO[Unit] =
    IO.defer:
      val orderCount = orderIdToJobDriver.size
      if orderCount == 0 then
        body
      else
        val sym = BlockingSymbol()
        sym.onInfo()
        logger.info(s"🟡 Stopping, waiting for $orderCount processes")
        Delayer.continually():
          IO:
            val orderIds = orderIdToJobDriver.unsafeToMap.keys
            if orderIds.nonEmpty then
              sym.onInfo()
              logger.info(s"🟡 Stopping, still waiting for ${orderIds.size} processes: ${
                orderIds.toArray.sorted.mkStringLimited(3)}")
        .background.surround:
          body
        .productR:
          IO:
            logger.log(sym.relievedLogLevel, s"🟢 All processes completed")

  def stopWorkflowJobs(workflow: Workflow): IO[Unit] =
    IO.defer:
      workflow.keyToJob.keys.toVector
        .flatMap(jobKeyToJobDriver.get)
        .parUnorderedTraverse:
          _.stop(SIGKILL/*just in case*/)
        .productR:
          val isOurs = workflow.keyToJob.keySet
          jobKeyToJobDriver.removeConditional((jobKey, _) => isOurs(jobKey))
        .void

  //private[subagent] def dedicateDirector(cmd: DedicateDirector, meta: CommandMeta)
  //: IO[Checked[Unit]] =
  //  director.value.flatMap {
  //    case Some(allo) =>
  //      allo.allocatedThing.dedicateDirector(cmd, meta)
  //
  //    case None =>
  //      director
  //        .updateChecked {
  //          case Some(allo) => IO.right(Some(allo))
  //          case None =>
  //            toDirector(cmd, meta)
  //              .flatMapT(_.toAllocated.map(allo => Right(Some(allo))))
  //        }
  //        .startAndForget
  //        .as(Left(AgentDirectorIsStartingProblem))
  //  }

  /** @param directorDetachesProcessedOrders The Director knows DetachProcessedOrders.
    *   COMPATIBLE with v2.9.1: A Director v2.9.1 detaches processed Orders with ReleaseEvents.
    */
  def executeCoupleDirector(cmd: CoupleDirector, directorDetachesProcessedOrders: Boolean)
  : IO[Checked[Unit]] =
    IO:
      for
        _ <- checkSubagentId(cmd.subagentId)
        _ <- checkSubagentRunId(cmd.subagentRunId)
        _ <- journal.eventWatch.checkEventId(cmd.eventId)
      yield ()
    .flatMapT: _ =>
      IO.defer:
        releaseEventsDetaches = !directorDetachesProcessedOrders // COMPATIBLE with v2.9.1
        if cmd.eventId == EventId.BeforeFirst then
          IO.right(())
        else
          releaseEvents(cmd.eventId).flatMapT: _ =>
            IO.whenA(directorDetachesProcessedOrders && cmd.detachProcessedOrdersUntilEventId):
              detachProcessedOrders(cmd.eventId)
            .map(Right(_))

  private def checkSubagentId(requestedSubagentId: SubagentId): Checked[Unit] =
    (requestedSubagentId == subagentId) !!
      SubagentIdMismatchProblem(requestedSubagentId, subagentId)

  def checkSubagentRunId(requestedSubagentRunId: SubagentRunId): Checked[Unit] =
    if requestedSubagentRunId != subagentRunId then
      val problem = SubagentRunIdMismatchProblem(subagentId)
      logger.warn:
        s"$problem, requestedSubagentRunId=$requestedSubagentRunId, " +
          s"agentRunId=${this.subagentRunId}"
      Left(problem)
    else
      Checked.unit

  private def awaitOrderAcknowledgements: IO[Unit] =
    logger.debugIO:
      IO.defer:
        val since = Deadline.now
        val oToP = orderToProcessing.unsafeToMap.toVector
        val sym = BlockingSymbol()
        List(0.s/*debug*/, 1.s/*info*/).foldMapM: delay =>
          // Wait a second before logging at info level
          IO:
            sym.escalate()
            logger.log(sym.logLevel,
              s"$sym Delaying shutdown until Agent Director has acknowledged processing of ${
                oToP.map(_._1).sorted.mkStringLimited(3)}")
          .delayBy(delay)
        .background.surround:
          oToP.parFoldMapA: (orderId, processing) =>
            processing.acknowledged.get *>
              IO(logger.log(sym.relievedLogLevel,
                s"Director has acknowledged processing of $orderId"))
          .as(true)
        .raceMerge:
          journal.whenDroppingEvents.as(false)
        .flatMap: allAcknowledged =>
          if allAcknowledged then
            IO:
              logger.log(sym.relievedLogLevel,
                s"🟢 Director has acknowledged processing of all orders after ${
                  since.elapsed.pretty}")
          else
            orderToProcessing.removeAll.map:
              _.keys.foreach: orderId =>
                logger.warn(s"Director has not acknowledged processing of $orderId")

  private def killAndStopAllJobs(signal: ProcessSignal): IO[Unit] =
    logger.debugIO("killAndStopAllJobs", signal):
      parForeachJobDriver: jobDriver =>
        jobDriver.stop(signal)
          .handleError: t =>
            logger.error(s"$jobDriver stop: ${t.toStringWithCauses}")

  def killAllProcesses(signal: ProcessSignal): IO[Unit] =
    logger.debugIO("killAllProcesses", signal):
      parForeachJobDriver: jobDriver =>
        jobDriver.killAllDueToShutdown(signal)
          .handleError: t =>
            logger.error(s"$jobDriver killAllProcesses: ${t.toStringWithCauses}")

  private def parForeachJobDriver(body: JobDriver => IO[Unit]): IO[Unit] =
    jobDrivers.flatMap:
      _.parFoldMapA:
        body

  private def jobDrivers: IO[Seq[JobDriver]] =
    jobKeyToJobDriver.toMap.map:
      _.values.toSeq

  def startOrderProcess(
    order: Order[Order.Processing],
    executeDefaultArguments: Map[String, Expression],
    timeoutAt: Option[Timestamp])
  : IO[Checked[FiberIO[OrderProcessed]]] =
    IO.defer:
      if isServiceStopping then
        IO.left(SubagentIsShuttingDownProblem)
      else
        _isUsed = true
        orderToProcessing.updateChecked(order.id):
          case Some(processing) =>
            if processing.order != order then
              val problem = Problem("Duplicate SubagentCommand.StartOrder with changed Order")
              logger.warn(s"${order.id}: $problem: ⏎")
              logger.warn(s"${order.id}  - incoming order: $order")
              logger.warn(s"${order.id}  - existing order: ${processing.order}")
              IO.left(problem)
            else
              // Operation is idempotent
              logger.debug(s"startOrderProcess ${order.id}: process has already been started")
              IO.right(processing)

          case None =>
            startOrderProcess2(order, executeDefaultArguments, timeoutAt)
              .map: fiber =>
                Right:
                  new Processing(order, fiber)
    .onError: t =>
      logger.error(s"🔥 startOrderProcess ${order.id}: ${t.toStringWithCauses}", t)
      // Tidy-up on failure
      orderToProcessing.remove(order.id).void
    .onProblem: problem =>
      logger.debug(s"⚠️  startOrderProcess ${order.id}: $problem")
      // Tidy-up on failure
      orderToProcessing.remove(order.id).void
    .map(_.map(_.fiber))

  private def startOrderProcess2(
    order: Order[Order.Processing],
    executeDefaultArguments: Map[String, Expression],
    timeoutAt: Option[Timestamp])
  : IO[FiberIO[OrderProcessed]] =
    startOrderProcess3(order, executeDefaultArguments, timeoutAt)
      .flatMap(_
        .joinStd
        .handleError(OrderOutcome.Failed.fromThrowable)
        .flatMap: outcome =>
          val orderProcessed = OrderProcessed(outcome)
          if journal.isHalted then
            // We simulate !!!
            logger.debug(s"⚠️ $orderProcessed suppressed because journal is halted")
            IO.pure(orderProcessed)
          else
            journal.persistOne(order.id <-: orderProcessed)
              .map(_.orThrow._1.value.event)
        .start)

  private def startOrderProcess3(
    order: Order[Order.Processing],
    executeDefaultArguments: Map[String, Expression],
    timeoutAt: Option[Timestamp])
  : IO[FiberIO[OrderOutcome]] =
    jobDriver(order.workflowPosition).flatMap:
      case Left(problem) =>
        IO.pure(OrderOutcome.Disrupted(problem): OrderOutcome).start

      case Right((workflowJob, jobDriver)) =>
        val releaseAssignment = orderIdToJobDriver.remove(order.id).void
        orderIdToJobDriver
          .put(order.id, jobDriver)
          .productR:
            stdObserversResource(order,
              keepLastErrLine = workflowJob.failOnErrWritten,
              maxWaitForStdouterr = workflowJob.maxWaitForStdouterr
            ).allocated
          .flatMap: (stdObservers, releaseStdObservers) =>
            jobDriver
              .runOrderProcess(order, executeDefaultArguments, timeoutAt, stdObservers)
              .guarantee(releaseStdObservers)
              .guarantee(releaseAssignment)
              .start
              .onErrorOrCancel(releaseStdObservers)
          .onErrorOrCancel(releaseAssignment)
          .recoverWith:
            case ProblemException(problem) if orderIdToJobDriver.isStoppingWith(problem) =>
              val processLost = OrderOutcome.processLost(SubagentShutDownBeforeProcessStartProblem)
              IO.pure(processLost: OrderOutcome).start

  private def stdObserversResource(
    order: Order[Order.Processing],
    keepLastErrLine: Boolean,
    maxWaitForStdouterr: Option[FiniteDuration])
  : ResourceIO[StdObservers] =
    import subagentConf.{outerrByteBufferSize, outerrQueueSize, stdouterr}
    for
      outErrStatistics <- OutErrStatistics.stdouterrToStatisticsResource
      stdObservers <- StdObservers.resource(
        outErrToJournalSink(order.id, outErrStatistics),
        byteBufferSize = outerrByteBufferSize,
        chunkSize = stdouterr.chunkSize,
        delay = stdouterr.delay,
        queueSize = outerrQueueSize,
        useErrorLineLengthMax = keepLastErrLine ? jobLauncherConf.errorLineLengthMax,
        maxWaitForStdouterr = maxWaitForStdouterr,
        label = s"${order.id}")
    yield
      stdObservers

  def releaseEvents(eventId: EventId): IO[Checked[Unit]] =
    journal.releaseEvents(eventId).flatMapT: _ =>
      persistedQueue.waitUntil(eventId)
        .logWhenItTakesLonger(s"releaseEvents($eventId)")
        .productR:
          IO.whenA(releaseEventsDetaches): // COMPATIBLE with v2.9.1
            detachProcessedOrders2(eventId)
        .map(Right(_))

  /** Detach the processed Orders whose OrderProcessed event is not after `eventId`,
    * terminating the StartOrderProcess idempotency detection. */
  def detachProcessedOrders(eventId: EventId): IO[Unit] =
    persistedQueue.waitUntil(eventId)
      .logWhenItTakesLonger(s"detachProcessedOrders($eventId)")
      .productR:
        detachProcessedOrders2(eventId)

  private def detachProcessedOrders2(eventId: EventId): IO[Unit] =
    IO.uncancelable: _ =>
      persistedQueue.takeOrderIdsUntil(eventId).flatMap: orderIds =>
        orderIds.traverse: orderId =>
          orderToProcessing.remove(orderId).flatMapSome: processing =>
            processing.acknowledged.complete(()).as(orderId)
        .map: detachedOrderIds_ =>
          val detachedOrderIds: Seq[OrderId] = detachedOrderIds_.flatten
          if detachedOrderIds.isEmpty then
            () //logger.trace(s"🪱 detachProcessedOrders($eventId): no Order detached")
          else
            logger.debug(s"detachProcessedOrders($eventId): detached ${
              detachedOrderIds.mkString(" ")}")

  private val stdoutCommitDelayOptions = CommitOptions(
    commitLater = true,
    delay = subagentConf.stdoutCommitDelay)

  private def outErrToJournalSink(
    orderId: OrderId,
    outErrStatistics: Map[StdoutOrStderr, OutErrStatistics])
  : OutErrToSink =
    (outErr: StdoutOrStderr, stdouterrStopper: AtomicStopper) =>
      stream =>
        val eventStream = stream.map(string => orderId <-: OrderStdWritten(outErr)(string))
        journal.persistStream(eventStream): (events, persistChunk) =>
          // The stopper is checked for each chunk while the persist is in progress.
          // A stop ends the stream.
          stdouterrStopper.resource.use:
            case Some(stopReason) =>
              IO.raiseError(OutErrStoppedException(stopReason))
            case None =>
              outErrStatistics(outErr).count(n = events.size, charCount = countChars(events)):
                persistChunk
        .recover:
          case OutErrStoppedException(stopReason) =>
            logger.debug(s"◼️ stdout/stderr persistence stopped: $stopReason")

  private def countChars(events: Seq[MaybeTsKeyedEvent[OrderStdWritten]]): Int =
    events.iterator.map(_.keyedEvent.event.chunk.length).sum

  // Create the JobDriver if needed
  private def jobDriver(workflowPosition: WorkflowPosition)
  : IO[Checked[(WorkflowJob, JobDriver)]] =
    journal.aggregate.map: state =>
      for
        workflow <- state.idToWorkflow.checked(workflowPosition.workflowId)
        jobKey <- workflow.positionToJobKey(workflowPosition.position)
        workflowJob <- workflow.keyToJob.checked(jobKey)
      yield
        jobKeyToJobDriver
          .getOrElseUpdate(jobKey,
            IO.defer:
              val jobConf = JobConf(
                jobKey, workflowJob, workflow, controllerId,
                sigkillDelay = workflowJob.sigkillDelay
                  .getOrElse(subagentConf.defaultJobSigkillDelay),
                jobLauncherConf.systemEncoding)
              JobDriver.start(JobDriver.Params(
                jobConf,
                id => journal.unsafeAggregate() /*live!*/.pathToJobResource.checked(id),
                JobLauncher.checked(jobConf, jobLauncherConf),
                fileValueState)))
          .map(workflowJob -> _)
    .flatMap(_.sequence)

  def killProcess(orderId: OrderId, signal: ProcessSignal): IO[Unit] =
    for
      maybeJobDriver <- IO(orderIdToJobDriver.get(orderId))
      _ <- maybeJobDriver
        .fold(IO(logger.debug(s"⚠️  killProcess $orderId => no JobDriver for Order"))):
          _.killProcess(orderId, signal)
    yield ()

  def longName: String =
    s"$subagentId in $agentPath for $controllerId"

  override def toString =
    s"DedicatedSubagent($longName)"


private object DedicatedSubagent:
  private val logger = Logger[this.type]
  private val ShutdownOrderAckWorryDurations = List(0.s/*debug*/, 1.s/*info*/, 3.s, 6.s, 10.s)

  def service(
    subagentId: SubagentId,
    subagentRunId: SubagentRunId,
    commandExecutor: SubagentCommandExecutor,
    journal: MemoryJournal[SubagentState],
    agentPath: AgentPath,
    agentRunId: AgentRunId,
    controllerId: ControllerId,
    jobLauncherConf: JobLauncherConf,
    subagentConf: SubagentConf)
    (using ioRuntime: IORuntime)
  : ResourceIO[DedicatedSubagent] =
    logger.debugResource:
      for
        _ <- OutErrStatistics.registerMXBean
        fileValueState <- Resource.fromAutoCloseable(IO:
          FileValueState(subagentConf.valueDirectory))
        eventIdSignal <- Resource.eval:
          SignallingRef[IO].of(journal.eventWatch.lastAddedEventId)
        persistedQueue = PersistedQueue(eventIdSignal)
        _ <- journal.registerOnPersistedCallback(persistedQueue.onPersisted)
        service <- Service.resource:
          DedicatedSubagent(
            subagentId, subagentRunId, commandExecutor, journal, agentPath, agentRunId, controllerId,
            jobLauncherConf, subagentConf, persistedQueue, fileValueState)
      yield
        service


  private final class Processing(
    val order: Order[Order.Processing]/*for check only*/,
    val fiber: FiberIO[OrderProcessed]):

    val acknowledged = Deferred.unsafe[IO, Unit]


  /** Links `OrderProcessed` events with its `EventId` such that `DetachProcessedOrders` (or
    * `ReleaseEvents`, COMPATIBLE with v2.9.1) can detach the `Order`. */
  private final class PersistedQueue(eventIdSignal: SignallingRef[IO, EventId]):
    private val queue = mutable.Queue.empty[(eventId: EventId, processedOrderId: OrderId)]

    private[DedicatedSubagent] def onPersisted(persisted: Persisted[SubagentState, Event])
    : IO[Unit] =
      IO:
        val seq = persisted.stampedKeyedEvents.collect:
          case Stamped(eventId, _, KeyedEvent(orderId: OrderId, event: OrderProcessed)) =>
            eventId -> orderId
        if seq.nonEmpty then
          queue.synchronized:
            queue.enqueueAll(seq)
      *>
        eventIdSignal.set(persisted.stampedKeyedEvents.last.eventId)

    /** Wait until `eventId` has been persisted.
      * @return OrderIds for enqueued EventIds of OrderProcessed event.
      */
    def waitUntil(eventId: EventId): IO[Unit] =
      eventIdSignal.waitUntil(_ >= eventId)

    /** @return OrderIds for enqueued EventIds of OrderProcessed event.
      */
    def takeOrderIdsUntil(eventId: EventId): IO[Vector[OrderId]] =
      IO:
        queue.synchronized:
          queue.dequeueWhile(_.eventId <= eventId).toVector
        .map(_.processedOrderId)


  private final case class StopParams(
    signal: Option[ProcessSignal] = Some(SIGKILL),
    dropEventsAfter: Option[FiniteDuration] = None)


  private final case class OutErrStoppedException(stopReason: String)
    extends RuntimeException(stopReason), NoStackTrace
