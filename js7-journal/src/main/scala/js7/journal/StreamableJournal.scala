package js7.journal

import cats.effect.IO
import js7.base.log.Logger
import js7.base.problem.Checked
import js7.base.problem.Checked.Ops
import js7.base.problem.Checked.RichCheckedF
import js7.data.event.EventCalc.given
import js7.data.event.{Event, EventCalc, JournaledState, MaybeTsKeyedEvent, TimeCtx}
import js7.journal.StreamableJournal.*
import js7.journal.{CommitOptions, Journal, Persisted}
import scala.annotation.targetName

trait StreamableJournal[S <: JournaledState[S]](chunkSize: Int):
  this: Journal[S] =>

  // Not used
  private def persistStreamAndIgnoreProblems[E <: Event](stream: fs2.Stream[IO, EventCalc[S, E]])
  : IO[Unit] =
    stream.through:
      persistAndIgnoreProblemsSink
    .compile.drain

  // Not used
  private def persistAndIgnoreProblemsSink[E <: Event]: fs2.Pipe[IO, EventCalc[S, E], Unit] =
    stream =>
      persistPipe(stream).handleProblem: problem =>
        logger.error(s"Persist failed: $problem")
      .drain

  // Not used
  private def persistStream[E <: Event](stream: fs2.Stream[IO, MaybeTsKeyedEvent[E]]): IO[Unit] =
    stream.through:
      persistPipe
    .map(_.orThrow)
    .compile.drain

  /** Throws when an event is inapplicable. */
  final def persistStream[E <: Event](
    stream: fs2.Stream[IO, MaybeTsKeyedEvent[E]])
    (surround: (Seq[MaybeTsKeyedEvent[E]], IO[Checked[Persisted[S, E]]]) =>
      IO[Checked[Persisted[S, E]]])
  : IO[Unit] =
    stream.through:
      persistPipe(surround)
    .map(_.orThrow)
    .compile.drain

  @targetName("persistPipe_events")
  private final def persistPipe[E <: Event]
  : fs2.Pipe[IO, MaybeTsKeyedEvent[E], Checked[Persisted[S, E]]] =
    _.chunkLimit(chunkSize).evalMap: chunk =>
      persist(StreamCommitOptions)(chunk.asSeq)

  @targetName("persistPipe_events_surround")
  final def persistPipe[E <: Event](
    surround: (Seq[MaybeTsKeyedEvent[E]], IO[Checked[Persisted[S, E]]]) =>
      IO[Checked[Persisted[S, E]]])
  : fs2.Pipe[IO, MaybeTsKeyedEvent[E], Checked[Persisted[S, E]]] =
    _.chunkLimit(chunkSize).evalMap: chunk =>
      surround(
        chunk.asSeq,
        persist(StreamCommitOptions)(chunk.asSeq))

  final def persistPipe[E <: Event]
  : fs2.Pipe[IO, EventCalc[S, E], Checked[Persisted[S, E]]] =
    _.chunkLimit(chunkSize).evalMap: chunk =>
      persistMultiple(chunk.map(Persist(StreamCommitOptions)))
    .unchunks

object StreamableJournal:

  private val logger = Logger[this.type]
  private val StreamCommitOptions = CommitOptions(/*TODO commitLater = true*/)
