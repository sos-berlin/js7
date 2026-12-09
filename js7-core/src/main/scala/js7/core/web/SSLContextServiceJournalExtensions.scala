package js7.core.web

import cats.effect.IO
import js7.base.catsutils.CatsExtensions.orThrow
import js7.base.fs2utils.StreamExtensions.interruptWhenF
import js7.base.io.https.CertificateWithRole
import js7.base.log.Logger
import js7.base.problem.ProblemException
import js7.base.utils.ScalaUtils.syntax.RichThrowable
import js7.common.https.SSLContextService
import js7.data.event.{Event, JournaledState, MaybeTsKeyedEvent}
import js7.data.server.ServerSettingEvent.CertificateEvent
import js7.journal.{Journal, StreamableJournal}

object SSLContextServiceJournalExtensions:

  private val logger = Logger[this.type]

  extension (sslContextService: SSLContextService)
    /** Continually persist the events emitted by SSLContextService.
      *
      * The stream ends quietly when the journal is halted (stopping or switched over),
      * or when the journal rejects an event for such a reason.
      * On any other problem or exception, the stream ends and an error is logged.
      * @param storedCertificates the certificates stored in the state `S`
      * @param toEvents           converts the certificate events to the events journaled in `S`,
      *                           for example with the key of the server.
      *                           It may add events, for example a missing ServerSetting.
      */
    def streamEventsToJournal[S <: JournaledState[S]](
      storedCertificates: S => Set[CertificateWithRole],
      journal: Journal[S] & StreamableJournal[S],
      toEvents: (S, Vector[CertificateEvent]) => IterableOnce[MaybeTsKeyedEvent[Event]])
    : IO[Unit] =
      sslContextService.eventCalcStream(storedCertificates, toEvents)
        .interruptWhenF:
          journal.untilHalted
        .through:
          journal.persistPipe
        .orThrow.compile.drain
        .handleError:
          // A persist in flight when the journal halts is rejected with one of these problems.
          // (Problem classes with arguments must be matched with `is`, not as a pattern.)
          case ProblemException(problem) if Journal.isHaltedJournalProblem(problem) =>
            logger.debug(s"HTTPS certificates are no longer persisted: $problem")
          case t =>
            logger.error(s"HTTPS certificates are no longer persisted: ${t.toStringWithCauses}",
              t.nullIfNoStackTrace)
