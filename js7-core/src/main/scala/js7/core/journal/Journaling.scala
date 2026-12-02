package js7.core.journal

import cats.effect.IO
import js7.base.log.Logger
import js7.base.problem.Checked.*
import js7.base.utils.ScalaUtils.syntax.*
import js7.data.Problems.{ClusterNodeHasBeenSwitchedOverProblem, ClusterNodeIsNotActiveProblem}
import js7.data.event.{Event, EventCalc, JournaledState}
import js7.journal.StreamableJournal

object Journaling:
  private val logger = Logger[this.type]

  /** Journals the EventCalcs of the stream (the changes of the HTTPS certificates).
    *
    * A failure is not expected. If the journal rejects the events or the stream fails,
    * the error is logged and the journaling ends. The server continues,
    * but later changes of the certificates are no longer journaled. */
  def eventCalcsToJournal[S <: JournaledState[S], E <: Event](
    journal: StreamableJournal[S])
    (stream: fs2.Stream[IO, EventCalc[S, E]])
  : IO[Unit] =
    stream.through:
      journal.persistPipe
    .handleProblem:
      case problem: (ClusterNodeHasBeenSwitchedOverProblem | ClusterNodeIsNotActiveProblem) =>
        logger.debug(s"HTTPS Certificates could not be journaled: $problem")
      case problem =>
        logger.error(s"HTTPS Certificates are no longer journaled: $problem")
    .compile.drain
    .handleError: t =>
      logger.error(s"HTTPS Certificates are no longer journaled: ${t.toStringWithCauses}",
        t.nullIfNoStackTrace)
