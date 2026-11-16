package js7.journal

import cats.effect.IO
import js7.base.log.Logger
import js7.base.problem.Checked
import js7.base.problem.Checked.Ops
import js7.data.event.EventCalc.given
import js7.data.event.{Event, JournaledState, MaybeTsKeyedEvent, TimeCtx}
import js7.journal.StreamableJournal.*
import js7.journal.{CommitOptions, Journal, Persisted}
import scala.util.control.NoStackTrace

trait StreamableJournal[S <: JournaledState[S]](chunkSize: Int):
  this: Journal[S] =>

  final def persistStream[E <: Event](
    stream: fs2.Stream[IO, MaybeTsKeyedEvent[E]])
    (surround: (Seq[MaybeTsKeyedEvent[E]], IO[Checked[Persisted[S, E]]]) =>
      IO[Checked[Persisted[S, E]]])
  : IO[Unit] =
    stream.through:
      persistPipe(surround)
    .map(_.orThrow)
    .compile.drain

  final def persistPipe[E <: Event](
    surround: (Seq[MaybeTsKeyedEvent[E]], IO[Checked[Persisted[S, E]]]) =>
      IO[Checked[Persisted[S, E]]])
  : fs2.Pipe[IO, MaybeTsKeyedEvent[E], Checked[Persisted[S, E]]] =
    _.chunkLimit(chunkSize).evalMap: chunk =>
      surround(
        chunk.asSeq,
        persist(StreamCommitOptions)(chunk.asSeq))


object StreamableJournal:
  private val logger = Logger[StreamableJournal.type]

  private val StreamCommitOptions = CommitOptions(
    commitLater = true,
    /*delay = subagentConf.stdoutCommitDelay*/)

  private final class PersistStoppedException extends RuntimeException, NoStackTrace:
    override def toString = "PersistStoppedException"
