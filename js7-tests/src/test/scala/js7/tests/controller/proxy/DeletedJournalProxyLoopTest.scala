package js7.tests.controller.proxy

import cats.effect.IO
import cats.effect.unsafe.IORuntime
import java.nio.file.Files.{delete, deleteIfExists}
import java.nio.file.Paths
import js7.base.io.file.FileUtils.syntax.RichPath
import js7.base.log.Logger
import js7.base.problem.ProblemException
import js7.base.test.OurTestSuite
import js7.base.thread.CatsBlocking.syntax.*
import js7.base.time.ScalaTime.*
import js7.base.utils.Atomic
import js7.base.utils.Atomic.extensions.*
import js7.base.utils.CatsBlocking.BlockingIOResource
import js7.base.utils.CatsUtils.Nel
import js7.common.pekkoutils.Pekkos
import js7.controller.client.PekkoHttpControllerApi.admissionsToApiResource
import js7.data.controller.ControllerEvent.ControllerReady
import js7.data.event.{EventId, KeyedEvent}
import js7.journal.file.JournalFiles
import js7.proxy.ControllerApi
import js7.proxy.data.event.ProxyStarted
import js7.tests.controller.proxy.DeletedJournalProxyLoopTest.*
import js7.tests.testenv.DirectoryProviderForScalaTest
import scala.concurrent.duration.{Deadline, FiniteDuration}

/** Looks for a reconnect loop inside the Proxy.
  *
  * The Proxy client reads the event stream from the running Controller,
  * with a single call of `eventAndStateStream`, and never restarts the stream itself.
  * While the stream is running, the Controller is shut down,
  * its journal files are deleted, and the Controller is started again with a fresh journal.
  * The Proxy then tries to continue seamlessly after its last EventId,
  * which is unknown to the restarted Controller.
  *
  * Expected: without fromEventId, the Proxy restarts from a new snapshot and does not loop quickly.
  * With fromEventId, the Proxy does not restart from a new snapshot, because it would lose events.
  * It ends the stream with the problem, which the client receives.
  */
final class DeletedJournalProxyLoopTest extends OurTestSuite, DirectoryProviderForScalaTest:

  private given IORuntime = ioRuntime

  protected val agentPaths = Nil
  protected val items = Nil

  "Test" in:
    // The client has its own ActorSystem and ControllerApi, independent of the Controller
    Pekkos.actorSystemResource("DeletedJournalProxyLoopTest-Client")
      .flatMap: actorSystem =>
        ControllerApi.resource(admissionsToApiResource(Nel.one(controllerAdmission))(using actorSystem))
      .blockingUse(99.s): api =>
        val lastEventId = Atomic(EventId.BeforeFirst)
        val proxyStartedCount = Atomic(0)
        val controllerReadyCount = Atomic(0)
        val streamTerminated = Atomic(false)
        val streamError = Atomic(Option.empty[Throwable])

        // A single stream, never restarted by the client
        val stream = api
          .eventAndStateStream(fromEventId = Some(EventId.BeforeFirst))
          .chunks
          .evalTap: chunk =>
            IO:
              chunk.last.foreach: o =>
                lastEventId := o.stampedEvent.eventId
              chunk.foreach: o =>
                o.stampedEvent.value match
                  case KeyedEvent(_, ProxyStarted) =>
                    proxyStartedCount += 1
                    logger.info(s"ProxyStarted eventId=${
                      EventId.toString(o.stampedEvent.eventId)}")
                  case KeyedEvent(_, _: ControllerReady) =>
                    controllerReadyCount += 1
                    logger.info(s"ControllerReady eventId=${
                      EventId.toString(o.stampedEvent.eventId)}")
                  case _ =>
          .compile.drain
          .attempt
          .flatMap: result =>
            IO:
              logger.info(s"Client's event stream terminated: $result")
              streamError := result.left.toOption
              streamTerminated := true

        // The Controller runs, the client starts and keeps reading the event stream
        val fiber = directoryProvider.runController(httpPort = controllerHttpPort): _ =>
          val fiber = stream.start.await(99.s)
          // Without fromEventId, the Proxy starts with the current snapshot,
          // which already contains ControllerReady
          waitUntil:
            controllerReadyCount.get() >= 1
          fiber
        val savedEventId = lastEventId.get()
        logger.info(s"Client has read until eventId=${EventId.toString(savedEventId)}")
        assert(savedEventId != EventId.BeforeFirst)

        // The Controller is stopped, the client's stream is still running.
        // Delete all journal files
        val journalFileBase = directoryProvider.controllerEnv.stateDir / "controller"
        val journalFiles = JournalFiles.listJournalFiles(journalFileBase).map(_.file)
        assert(journalFiles.nonEmpty)
        for file <- journalFiles do
          logger.info(s"Delete $file")
          delete(file)
        deleteIfExists(Paths.get(s"$journalFileBase-journal"))  // Symbolic link

        // Restart the Controller with a fresh journal.
        // The Proxy continues after its last EventId, unknown to the new journal
        directoryProvider.runController(httpPort = controllerHttpPort): _ =>
          proxyStartedCount := 0
          controllerReadyCount := 0
          sleep(observationDuration)

          logger.info(s"Within $observationDuration: " +
            s"${proxyStartedCount.get()} ProxyStarted, " +
            s"${controllerReadyCount.get()} ControllerReady, " +
            s"streamTerminated=${streamTerminated.get()}, " +
            s"lastEventId=${EventId.toString(lastEventId.get())}")

          fiber.cancel.await(99.s)

          // The Proxy does not restart. The client gets the problem as the stream's error
          assert(streamTerminated.get())
          assert(streamError.get().flatMap(ProblemException.unapply)
            .exists(problem => TornProblemRegex.findFirstIn(problem.toString).isDefined))
          assert(proxyStartedCount.get() == 0)

  private def waitUntil(condition: => Boolean): Unit =
    val deadline = Deadline.now + 99.s
    while !condition do
      if deadline.isOverdue() then fail("Condition not met within 99s")
      Thread.sleep(10)

  private def sleep(duration: FiniteDuration) =
    Thread.sleep(duration.toMillis)


private object DeletedJournalProxyLoopTest:
  private val logger = Logger[this.type]

  private val observationDuration = 5.s

  private val TornProblemRegex =
    "UnknownEventId|SnapshotForUnknownEventId|EventSeqTorn|OldEventId".r
