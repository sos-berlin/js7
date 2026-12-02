package js7.journal.file

import cats.effect.kernel.{DeferredSink, Outcome}
import cats.effect.{Deferred, IO, Resource, ResourceIO}
import cats.syntax.flatMap.*
import cats.syntax.foldable.*
import cats.syntax.option.*
import cats.syntax.traverse.*
import fs2.Chunk
import js7.base.catsutils.CatsEffectExtensions.{False, True, startAndForget}
import js7.base.catsutils.CatsEffectUtils.{outcomeToEither, whenDeferred}
import js7.base.fs2utils.StreamExtensions.interruptWhenF
import js7.base.log.Logger.syntax.*
import js7.base.log.{BlockingSymbol, Logger}
import js7.base.metering.CallMeter
import js7.base.monixutils.AsyncVariable
import js7.base.problem.Checked
import js7.base.problem.Checked.catchNonFatalFlatten
import js7.base.service.Service
import js7.base.system.startup.StartUp
import js7.base.time.ScalaTime.*
import js7.base.utils.Atomic.extensions.*
import js7.base.utils.ByteUnits.toKBGB
import js7.base.utils.CatsUtils.syntax.{RichResource, logWhenMethodTakesLonger, whenItTakesLonger}
import js7.base.utils.ScalaUtils.syntax.*
import js7.base.utils.{Allocated, Atomic}
import js7.common.jsonseq.PositionAnd
import js7.data.Problems.ClusterNodeHasBeenSwitchedOverProblem
import js7.data.cluster.ClusterEvent.{ClusterCoupled, ClusterPassiveLost, ClusterResetStarted, ClusterSwitchedOver}
import js7.data.cluster.ClusterState
import js7.data.event.JournalEvent.{JournalEventsReleased, SnapshotTaken}
import js7.data.event.{AnyKeyedEvent, Event, EventId, KeyedEvent, SnapshotableState, Stamped, TimeCtx}
import js7.journal.file.Committer.*
import js7.journal.file.FileJournal.*
import js7.journal.file.JournalFiles.extensions.updateSymbolicLink
import js7.journal.file.write.EventJournalWriter
import js7.journal.log.JournalLogger
import js7.journal.log.JournalLogger.LoggablePersist
import js7.journal.problems.Problems.JournalKilledProblem
import js7.journal.{CommitOptions, Persisted}
import scala.collection.IndexedSeqView
import scala.collection.immutable.VectorBuilder
import scala.concurrent.duration.Deadline
import scala.language.unsafeNulls

/** Provides the nested class CommitterService. */
transparent trait Committer[S <: SnapshotableState[S]]:
  this: FileJournal[S] =>

  private val currentService = AsyncVariable(none[Allocated[IO, CommitterService]])
  private var _isSwitchedOver = false
  private val switchedOver = Deferred.unsafe[IO, Unit]
  private val committerTerminatedUnexpectedly = Deferred.unsafe[IO, Either[Throwable, Unit]]
  private val journalLogger = JournalLogger(conf)
  private val statistics = new Statistics

  protected final def logStatistics(): Unit =
    statistics.logLine.foreach:
      logger.debug

  protected final def whenCommitterTerminatedUnexpectedly: IO[Either[Throwable, Unit]] =
    committerTerminatedUnexpectedly.get

  protected final def isSwitchedOver =
    _isSwitchedOver

  /** Completes when ClusterSwitchedOver has been applied and no more events are accepted. */
  protected final def untilSwitchedOver: IO[Unit] =
    switchedOver.get

  protected final def startCommitter(isStarting: Boolean): IO[Unit] =
    currentService.update:
      case Some(_) => IO.raiseError:
        new IllegalStateException("startCommitter but Committer is already running")
      case None =>
        CommitterService.service(isStarting = isStarting)
          .toAllocated
          .productL:
            releaseObsoleteEvents
          .map(Some(_))
    .void

  protected final def stopCommitter: IO[Unit] =
    currentService.update:
      case None => IO.none
      case Some(allocated) => allocated.release.as(None)
    .void
    .logWhenMethodTakesLonger

  /** Release a concurrent persist operation, which waits for the missing acknowledgement and
    * blocks the persist lock.
    *
    * THIS AVOIDS A DEADLOCK.
    *
    * MUST BE CALLED WHEN PASSIVE NODE IS LOST:
    * - before emitting ClusterPassiveLost
    * - on ClusterCommand.ClusterPassiveDown (when waiting for ack for ClusterActiceNodeShutDown)
    */
  final def onPassiveLost: IO[Unit] =
    noMoreAcks("onPassiveLost")


  // CommitterService //

  /** The CommitterService writes a single journal file, starting with a snapshot. */
  private final class CommitterService(eventWriter: EventJournalWriter)
  extends Service.StoppableByRequest:
    import CommitterService.waitForAck

    private val processingPassiveLost = Atomic(0)
    private val snapshotBecauseBig = Atomic(false)

    override def toString = "CommitterService"

    protected def startService =
      runService:
        IO.uncancelable: _ =>
          (untilServiceStopRequested *> persistQueue.offer(None))
            .background.surround:
              runCommitPipeline
            .guaranteeCase: outcome =>
              IO.unlessA(isServiceStopping):
                whenBeingKilled.tryGet.map(_.isDefined).flatMap: isKilling =>
                  // Warning might be duplicate with Service warnings?
                  outcome match
                    case Outcome.Succeeded(_) =>
                      logger.warn:
                        if isKilling then "Committer has been killed"
                        else "Committer terminated unexpectedly"
                    case Outcome.Errored(t) =>
                      logger.warn(s"Committer terminated unexpectedly with ${t.toStringWithCauses}")
                    case Outcome.Canceled() =>
                      logger.warn("Committer has been cancelled")
                  IO.whenA(!isKilling):
                    committerTerminatedUnexpectedly.complete:
                      outcomeToEither(outcome).rightAs(())
                    .void

    private def runCommitPipeline: IO[Unit] =
      logger.traceIO:
        fs2.Stream.fromQueueNoneTerminated(persistQueue, conf.concurrentPersistLimit)
          // With bigger conf.concurrentPersistLimit, we need more memory.
          // Events have very different sizes, OrderStdoutWritten may require ~3*8KiB.
          // TODO How to limit memory usage of a chunk?
          // We want to allow many small events.
          .mapChunks(_.flatten)
          .through:
            commitPipeline
          .interruptWhenF(whenBeingKilled.get)
          .compile.drain

    // The pipeline //
    private def commitPipeline: fs2.Pipe[IO, QueuedPersist[S], Nothing] = _
      .prefetch // Process upstream concurrently //
      .chunks
      // Check cancellation and apply events //
      .evalMapChunk: chunk =>
        // Preserve the chunks for faster processing!
        chunk.flatTraverse: queuedPersist =>
          queuedPersist.canceled.get.flatMap:
            case false => IO.pure(Chunk.singleton(queuedPersist))
            case true => queuedPersist.onCanceled.as(Chunk.empty)
        .flatMap: chunk =>
          meterEventCalc:
            applyEventCalcs(chunk)
              .timed.map: (duration, o) =>
                bean.eventCalcNanos += duration.toNanos
                o
      .filter(_.nonEmpty)
      .prefetch // Process upstream concurrently //
      // Jsonize and write to file //
      .evalMap: chunk =>
        // TODO use (commitOptions.delay max conf.delay) - options.alreadyDelayed
        //<editor-fold desc="// delay code ...">
        //val delay = chunk.iterator.map: applied =>
        //  (applied.commitOptions.delay max conf.delay) - applied.commitOptions.alreadyDelayed
        //.max
        //IO.whenA(delay.isPositive):
        //  Logger.trace(s"### delay ${delay.pretty}")
        //  IO.sleep(delay)
        //.productR:
        //</editor-fold>
          writeToFile(chunk)
            .timed.map: (duration, o) =>
              bean.jsonWriteNanos += duration.toNanos
              o
        // maybe optimize: flush/commit concurrently, but only whole lines must be flushed
      // OrderStdoutEvents are removed from Written
      .unchunks
      .conflateChunks(Int.MaxValue) // Process upstream concurrently //
      // Await passive cluster node acknowledgement //
      // Per Chunk, not per Written, to avoid an fs2 step for each Written
      .evalTap:
        _.traverse_ : written =>
          val clusterState = written.aggregate.clusterState
          IO.unlessA(clusterState.isInstanceOf[ClusterState.Coupled]):
            // Do not switch requireClusterAck on, because
            // TODO ClusterResetStarted doesn't leave the Coupled state
            noMoreAcks(clusterState.getClass.getSimpleName)
          .productR:
            waitForAck(
              eventId = written.eventId, lastStamped = written.lastStamped, n = written.eventCount)
          .map: isAck =>
            written.isAcknowledged = isAck
      .unchunks
      .conflateChunks(Int.MaxValue) // Process upstream concurrently //
      // Completion: Logging, statistics, update EventWatch //
      .evalTap: chunk =>
        val writtenView = chunk.asSeq.view
        val lastWritten = chunk(chunk.size - 1)
        val eventCount = writtenView.map(_.eventCount).sum
        state.updateDirect:
          _.copy(committed = lastWritten.aggregate)
        .productR:
          IO:
            logCommittedAndDoStatistics(writtenView, eventCount, lastWritten.aggregate)
            eventWriter.onCommitted(lastWritten.positionAndEventId, n = eventCount)
      .evalTap: chunk =>
        chunk.foldMapM: written =>
          written.completePersistOperation
      .evalTap: chunk =>
        // flushed.stampedKeyedEvents have been dropped when commitOptions.commitLater
        chunk.flatMap(o => Chunk.from(o.stampedKeyedEvents)).foldMapM: stamped =>
          possiblySwitchAck(stamped)
      .evalTap: chunk =>
        IO.whenA(shouldReleaseObsoleteEvents(chunk)):
          releaseObsoleteEvents
      .evalMap: _ =>
        maybeDoASnasphot
      .drain

    private def applyEventCalcs(chunk: Chunk[QueuedPersist[S]]): IO[Chunk[Applied]] =
      state.updateWithResult: state =>
        IO:
          val ctx = TimeCtx(clock.now(), StartUp.elapsed)
          chunk.asSeq.view.scanLeft(state -> new VectorBuilder[Checked[Applied]]):
            case ((state, results), queuedPersist) =>
              applyEventCalc2(state, queuedPersist, ctx) match
                case Left(problem) => state -> (results += Left(problem))
                case Right(applied) =>
                  state.copy(
                    uncommitted = applied.aggregate,
                    totalEventCount = state.totalEventCount + applied.stampedKeyedEvents.size
                  ) -> (results += Right(applied))
          .last
      .map: results =>
        chunk.zip(Chunk.from(results.result()))
      .flatMap:
        _.flatTraverse:
          case (queuedPersist, Left(problem)) =>
            queuedPersist.completePersistedWithProblem(problem)
              .as(Chunk.empty)
          case (queuedPersist, Right(applied)) =>
            if applied.stampedKeyedEvents.isEmpty then
              bean.persistTotal += 1
              bean.persistNanos += queuedPersist.persist.since.time.toNanos - System.nanoTime
              // When no events, exit early //
              (applied.completeApplied *> applied.completePersistOperation)
                .as(Chunk.empty)
            else if _isSwitchedOver then
              val problem = ClusterNodeHasBeenSwitchedOverProblem(
                event = applied.stampedKeyedEvents.head.value.event.getClass.shortClassName)
              logger.warn(problem.toString)
              applied.logInfo("🚫 ")
              queuedPersist.completePersistedWithProblem(problem).as(Chunk.empty)
            else if isBeingKilled then
              queuedPersist.completePersistedWithProblem(JournalKilledProblem)
                .as(Chunk.empty)
            else
              applied.stampedKeyedEvents.lastOption.map(_.value.event).match
                case Some(_: ClusterSwitchedOver) =>
                  IO:
                    logger.debug("ClusterSwitchedOver: no more events are accepted")
                    _isSwitchedOver = true
                  .productR:
                    switchedOver.complete(()).void
                case Some(_: ClusterPassiveLost) =>
                  processingPassiveLost += 1
                  // onPassiveLost should already have switched off acks
                  noMoreAcks("ClusterPassiveLost event")
                case _ => IO.unit
              .productR:
                applied.completeApplied
              .as:
                Chunk.singleton(applied)

    private def applyEventCalc2(state: State[S], queuedPersist: QueuedPersist[S], ctx: TimeCtx)
    : Checked[Applied] =
      catchNonFatalFlatten:
        // Calculate events //
        queuedPersist.persist.eventCalc.calculate(state.uncommitted, ctx)
      .map: coll =>
        if conf.slowCheckState && coll.hasEvents then
          assertIsRecoverable(state.uncommitted, coll.keyedEvents)
        val stamped = coll.timestampedKeyedEvents.map(eventIdGenerator.stamp)
        val aggregate = stamped.lastOption.fold(coll.aggregate): last =>
          coll.aggregate.withEventId(last.eventId)
        Applied.fromQueueEntry(queuedPersist,
          coll.originalAggregate, stamped, aggregate, eventNumber = state.totalEventCount + 1)

    private def writeToFile(chunk: Chunk[Applied]): IO[Chunk[Written]] =
      IO.blocking:
        meterJsonWrite:
          val written =
            chunk.map: applied =>
              import applied.{commitOptions, stampedKeyedEvents}
              val posAndEventId = eventWriter.writeEventsSync(
                stampedKeyedEvents,
                transaction = commitOptions.transaction)
              Written.fromApplied(applied, posAndEventId)
          eventWriter.flush(sync = conf.syncOnCommit)
          bean.fileSize = eventWriter.fileLength
          JournalLogger.markChunkForLogging(written)
          written

    private def logCommittedAndDoStatistics(
      writtenView: IndexedSeqView[Written], eventCount: Int, aggregate: S)
    : Unit =
      journalLogger.logCommitted(writtenView)

      bean.eventTotal += eventCount
      val writtenPersistCount = writtenView.size
      val now = System.nanoTime
      bean.persistTotal += writtenPersistCount
      bean.persistNanos += writtenView.map(w => now - w.since.time.toNanos).sum
      bean.commitTotal += writtenPersistCount // Would differ if commitLater is implemented
      S.updateStaticReference(aggregate)

      statistics.onPersisted(persistCount = writtenPersistCount, eventCount,
        since = writtenView.iterator.map(_.since).min)

    private def possiblySwitchAck(stamped: Stamped[AnyKeyedEvent]): IO[Unit] =
      stamped.value.event match
        case _: ClusterCoupled =>
          IO.defer:
            if processingPassiveLost.get() > 0 then
              IO:
                logger.warn("ClusterCoupled but ClusterPassiveLost is enqueued")
            else
              logger.info:
                "Cluster is coupled: Start requiring acknowledgements from passive cluster node"
              requireClusterAck.set(true)
                .productR(IO:
                  releaseEventIdsAfterClusterCoupledAck = Some(stamped.eventId))

        case event: ClusterPassiveLost =>
          IO:
            processingPassiveLost -= 1
            // requireClusterAck should already be false

        case event: (/*ClusterFailedOver | ClusterSwitchedOver | ClusterActiveNodeShutDown
          | */ClusterResetStarted) =>
          // TODO ClusterResetStart should switch to something like ClusterState.Reset
          noMoreAcks(event.getClass.getSimpleName)

        case _ => IO.unit

    private def shouldReleaseObsoleteEvents(chunk: Chunk[Written]): Boolean =
      chunk.exists: written =>
        written.stampedKeyedEvents.exists: stamped =>
          stamped.value.event match
            // (But SnapshotTaken does not run through the committer)
            case SnapshotTaken | _: JournalEventsReleased => true
            case _ => false

    private def maybeDoASnasphot: IO[Unit] =
      IO.defer:
        IO.whenA(!isServiceStopping && isJournalFileTooBig):
          IO.unlessA(snapshotBecauseBig.getAndSet(true)):
            logger.debug(s"takeSnapshot because written size ${toKBGB(eventWriter.bytesWritten)
              } is above the limit ${toKBGB(conf.fileSizeLimit)}")
            // takeSnapshot stops this Committer and starts new one. This is recursive !!!
            takeSnapshot
              .guarantee(IO:
                snapshotBecauseBig := false)
              // Must run concurrently to avoid a deadlock due to recursion (?)
              .startAndForget

    private def isJournalFileTooBig =
      eventWriter.bytesWritten >= conf.fileSizeLimit &&
        eventWriter.eventCount >= 2 * estimatedSnapshotSize()

    private val estimatedSnapshotSize = new (() => Long):
      private var lastEventCount = Long.MinValue
      private var cachedResult = 0L

      def apply(): Long =
        // Avoid call estimatedSnapshotSize too often
        if eventWriter.eventCount > lastEventCount + conf.snapshotSizeEstimateEventThreshold then
          lastEventCount = eventWriter.eventCount
          cachedResult =
            meterEstimatedSnapshotSize:
              state.get.committed.estimatedSnapshotSize
        cachedResult
  end CommitterService

  private object CommitterService:
    def service(isStarting: Boolean): ResourceIO[CommitterService] =
      for
        eventWriter <- journalFileWriterCompleteResource(isStarting = isStarting)
        committerService <- Service.resource(new CommitterService(eventWriter))
      yield
        committerService

    private final def journalFileWriterCompleteResource(isStarting: Boolean)
    : ResourceIO[EventJournalWriter] =
      Resource:
        state.updateWithResult: state =>
          startNewJournalFile(state, isStarting = isStarting)
            .map: (aggregate, allocatedEventWriter) =>
              S.updateStaticReference(aggregate)
              val state_ = state.copy(
                uncommitted = aggregate,
                committed = aggregate,
                totalEventCount = state.totalEventCount + 1 /*SnapshotTaken*/)
              state_ -> allocatedEventWriter

    private def startNewJournalFile(state: State[S], isStarting: Boolean)
    : IO[(S, (EventJournalWriter, IO[Unit]))] =
      IO.defer:
        val since = Deadline.now
        assertNothingIsUncommitted(state)
        for
          (fileEventId, fileLengthBeforeEvents, snapshotTaken, aggregate) <-
            writeSnapshot(state)
          (eventWriter, release) <-
            eventWriterResource(fileEventId = fileEventId, snapshotTaken).allocated
          _ <- IO:
            eventWriter.onJournalingStarted(fileLengthBeforeEvents = fileLengthBeforeEvents)
          _ <- onSnapshotTaken(eventWriter, snapshotTaken, eventNumber = state.totalEventCount, since,
            isStarting = isStarting)
          _ <- IO:
            val how = if conf.syncOnCommit then "(with sync)" else "(without sync)"
            logger.debug(s"Snapshot written $how to journal file ${eventWriter.file.getFileName}")
        yield
          (aggregate, eventWriter -> release)

    private def assertNothingIsUncommitted(state: State[S]): Unit =
      if state.uncommitted ne state.committed then
        if state.uncommitted == state.committed then
          logger.error("💥 state.uncommitted ne state.committed DESPITE state.uncommitted == state.committed")
        else
          logger.error("💥 state.uncommitted != state.committed")
        logger.info(s"state.uncommitted=⏎")
        state.uncommitted.emitLineStream(logger.info(_))
        logger.info(s"state.committed=⏎")
        state.committed.emitLineStream(logger.info(_))
        throw new AssertionError("Snapshotter: state.uncommitted != state.committed")

    private def eventWriterResource(
      fileEventId: EventId,
      snapshotTaken: Stamped[KeyedEvent[SnapshotTaken]])
    : ResourceIO[EventJournalWriter] =
      Resource.make(
        acquire =
          IO.blocking:
            val eventWriter = EventJournalWriter(
              journalLocation,
              fileEventId = fileEventId,
              after = snapshotTaken.eventId,
              journalId, journalingObserver, bean,
              simulateSync = conf.simulateSync,
              initialEventCount = 1 /*SnapshotTaken has been written*/)
            journalLocation.updateSymbolicLink(eventWriter.file)
            eventWriter)(
        release = eventWriter =>
          IO.blocking:
            if isSwitchedOver || _suppressSnapshotWhenStopping then
              eventWriter.flush(sync = false)
              eventWriter.close()
            else
              eventWriter.closeProperly(sync = conf.syncOnCommit))

    private final def onSnapshotTaken(
      eventWriter: EventJournalWriter,
      snapshotTaken: Stamped[KeyedEvent[SnapshotTaken]],
      eventNumber: Long,
      since: Deadline,
      isStarting: Boolean)
    : IO[Unit] =
      IO.defer:
        if isStarting then
          // This is because after starting a Coupled active node,
          // the passive node is still not ready to acknowledged,
          // instead we get a deadlock with endless ClusterRecouple retries
          // TODO Maybe issue an PassiveLost after first SnapshotToken after actice node start,
          //  to change to ClusterState.PassiveLost ?
          IO.False
        else
          waitForAck(snapshotTaken.eventId, Some(snapshotTaken), n = 1)
      .flatMap: isAcknowledged =>
        IO:
          bean.eventTotal += 1
          statistics.onPersisted(persistCount = 1, eventCount = 1, since)
          journalLogger.logCommitted(snapshotTaken :: Nil,
            eventNumber = eventNumber,
            since,
            clusterState = unsafeAggregate().clusterState.getClass.simpleScalaName,
            isAcknowledged = isAcknowledged)
          eventWriter.onCommitted(eventWriter.fileLengthAndEventId, n = 1)

    /** Wait for acknowledgement of passive cluster node.
      *
      * On ClusterPassiveLost terminate with false.
      *
      * @param lastStamped only for logging
      * @param n number of events, only for logging
      * @return true iff the passive node has acknowledged the events.
      */
    private def waitForAck(eventId: EventId, lastStamped: Option[Stamped[AnyKeyedEvent]], n: Int)
    : IO[Boolean] =
      requireClusterAck.get.flatMap: requireAck =>
        if !requireAck then
          IO.False
        else
          ackSignal.get.flatMap: ack =>
            if eventId <= ack then
              IO.True
            else
              logWaitingForAck(eventId, lastStamped, n):
                meterAck:
                  ackSignal.waitUntil(eventId <= _).as(true)
                    .timed.map: (duration, o) =>
                      bean.ackNanos += duration.toNanos
                      o
                  .race:
                    // Cancel waiting on ClusterPassiveLost
                    requireClusterAck.waitUntil(!_) *> IO:
                      logger.debug:
                        "requireClusterAck has become false, now cancel waiting for acknowledgement"
                      false
                  .map(_.merge)

    private def logWaitingForAck[A](
      eventId: EventId, lastStamped: Option[Stamped[AnyKeyedEvent]], n: Int)
      (body: IO[A])
    : IO[A] =
      logger.traceIO(s"waitForAck $eventId awaiting ack for $n events"):
        IO.defer:
          val sym = new BlockingSymbol
          val since = Deadline.now
          body
            .whenItTakesLonger(conf.ackWarnDurations): elapsed =>
              //val lastStampedEvent = persistBuffer.view
              //  .collect { case o: StandardPersist => o }
              //  .takeWhile(_.since.elapsed >= ackWarnMinimumDuration)
              //  .flatMap(_.stampedSeq).lastOption.fold("(unknown)")(_
              //  .toString.truncateWithEllipsis(200))
              ackSignal.get.flatMap: lastAck =>
                IO:
                  sym.onWarn()
                  val event = lastStamped.fold(""): stamped =>
                    s" ${stamped.value.event.getClass.simpleScalaName}"
                  logger.warn(s"$sym Waiting for ${
                    elapsed.pretty} for acknowledgement from passive cluster node of ${
                    n} events until $eventId${
                    event}, last acknowledged: ${EventId.toString(lastAck)}")
            .productL:
              whenDeferred(sym.warnLogged):
                IO:
                  logger.info(s"🟢 Events until $eventId have finally been acknowledged after ${
                    since.elapsed.pretty}")
            .productL:
              IO(sym.clear())
  end CommitterService // object


  private sealed trait AppliedOrWritten:
    val originalAggregate: S
    val stampedKeyedEvents: Vector[Stamped[AnyKeyedEvent]]
    val aggregate: S
    val commitOptions: CommitOptions
    val metering: CallMeter.Metering
    protected val whenPersisted: DeferredSink[IO, Checked[Persisted[S, Event]]]

    def nonEmpty: Boolean

    final def completePersistOperation: IO[Unit] =
      IO.defer:
        FileJournal.persistMeter.stopMetering(metering)
        whenPersisted.complete(Right(persisted)).void

    protected final def persisted: Persisted[S, Event] =
      Persisted(originalAggregate, stampedKeyedEvents, aggregate)

    //def traceLog(): Unit =
    //  val prefix = if this.isInstanceOf[Written] then "✔︎" else "+"
    //  stampedKeyedEvents.foreachWithBracket(
    //    if commitOptions.transaction then Round else Square
    //  ): (o, br) =>
    //    logger.trace(s"$prefix$br$o")


  /** Events of an Persist have been applied to State#uncommitted. */
  private final case class Applied(
    originalAggregate: S,
    stampedKeyedEvents: Vector[Stamped[AnyKeyedEvent]],
    aggregate: S,
    eventNumber: Long,
    commitOptions: CommitOptions,
    since: Deadline,
    metering: CallMeter.Metering,
    whenApplied: DeferredSink[IO, Checked[Persisted[S, Event]]],
    whenPersisted: DeferredSink[IO, Checked[Persisted[S, Event]]])
  extends AppliedOrWritten:
    def nonEmpty = stampedKeyedEvents.nonEmpty

    def completeApplied: IO[Unit] =
      whenApplied.complete(Right(persisted))
        .void

    def logInfo(prefix: String = "") =
      stampedKeyedEvents.foreachWithBracket(): (o, br) =>
        logger.info(s"$prefix$br$o")

  private object Applied:
    def fromQueueEntry(queuedPersist: QueuedPersist[S],
      original: S, stamped: Vector[Stamped[AnyKeyedEvent]], aggregate: S, eventNumber: Long)
    : Applied =
      Applied(
        original, stamped, aggregate, eventNumber = eventNumber,
        queuedPersist.persist.commitOptions,
        queuedPersist.persist.since,
        queuedPersist.metering,
        queuedPersist.whenApplied,
        queuedPersist.whenPersisted)


  /** Events of an Persist have been written and flushed to the journal file. */
  private final class Written private/*not copyable due to vars in LoggablePersist*/(
    val eventId: EventId,
    val eventCount: Int,
    val lastStamped: Option[Stamped[AnyKeyedEvent]],
    val originalAggregate: S,
    val stampedKeyedEvents: Vector[Stamped[AnyKeyedEvent]],
    val aggregate: S,
    val since: Deadline,
    val eventNumber: Long,
    val commitOptions: CommitOptions,
    val metering: CallMeter.Metering,
    val whenPersisted: DeferredSink[IO, Checked[Persisted[S, Event]]],
    val positionAndEventId: PositionAnd[EventId])
  extends AppliedOrWritten with LoggablePersist:
    def isTransaction = commitOptions.transaction
    def stampedSeq = stampedKeyedEvents
    def nonEmpty = eventCount > 0
    def clusterState: String = aggregate.clusterState.getClass.simpleScalaName
    def dropped = false

  private object Written:
    def fromApplied(
      applied: Applied,
      positionAndEventId: PositionAnd[EventId])
    : Written =
      val lastStamped = applied.stampedKeyedEvents.lastOption
      Written(
        eventId = lastStamped.fold(applied.aggregate.eventId)(_.eventId),
        eventCount = applied.stampedKeyedEvents.size,
        lastStamped,
        applied.originalAggregate,
        if applied.commitOptions.commitLater then
          // Reduce heap usage. The (OrderStdWritten) events will neither be logged nor returned.
          Vector.empty
        else
          applied.stampedKeyedEvents,
        applied.aggregate, applied.since, applied.eventNumber, applied.commitOptions,
        applied.metering,
        applied.whenPersisted,
        positionAndEventId)


private[journal] object Committer:
  private val logger = Logger[this.type]
  private val meterEstimatedSnapshotSize = CallMeter("FileJournal.estimatedSnapshotSize")
  private val meterEventCalc = CallMeter("FileJournal.EventCalc")
  private val meterJsonWrite = CallMeter("FileJournal.jsonWrite")
  private val meterAck = CallMeter("FileJournal.ack")
