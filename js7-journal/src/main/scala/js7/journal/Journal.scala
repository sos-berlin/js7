package js7.journal

import cats.effect.IO
import js7.base.problem.{Checked, Problem}
import js7.base.service.Problems.ServiceStoppedProblem
import js7.base.service.Service
import js7.data.Problems.ClusterNodeHasBeenSwitchedOverProblem
import js7.data.event.KeyedEvent.NoKey
import js7.data.event.{Event, EventCalc, JournalId, JournaledState, KeyedEvent, MaybeTsKeyedEvent, NoKeyEvent, Stamped}
import js7.journal.CommitOptions.Transaction
import js7.journal.problems.Problems.JournalKilledProblem
import js7.journal.watch.EventWatch
import scala.Conversion.into
import scala.annotation.targetName
import scala.concurrent.duration.Deadline
import scala.language.unsafeNulls

trait Journal[S <: JournaledState[S]] extends Service:

  def journalId: JournalId

  def aggregate: IO[S]

  def unsafeAggregate(): S

  def unsafeUncommittedAggregate(): S

  def isHalted: Boolean

  /** Completes when the journal does not accept events anymore,
    * because it is stopping or the cluster node has been switched over.
    *
    * For a stream of events, which should end then instead of being rejected with a Problem. */
  def untilHalted: IO[Unit]

  def eventWatch: EventWatch

  def whenNoFailoverByOtherNode: IO[Unit]

  protected def persistSingle[E <: Event](persist: Persist[S, E])
  : IO[Checked[Persisted[S, E]]]

  protected def persistMultiple[E <: Event](persists: fs2.Chunk[Persist[S, E]])
  : IO[fs2.Chunk[Checked[Persisted[S, E]]]] =
    persists.traverse: persist =>
      persistSingle(persist)

  final def persist[E <: Event](keyedEvent: MaybeTsKeyedEvent[E]): IO[Checked[Persisted[S, E]]] =
    persist[E]():
      EventCalc.pure(keyedEvent)

  final def persist[E <: Event](keyedEvents: IterableOnce[MaybeTsKeyedEvent[E]])
  : IO[Checked[Persisted[S, E]]] =
    persist[E]():
      EventCalc.pure(keyedEvents)

  final def persist[E <: Event](
    options: CommitOptions = CommitOptions.default,
    since: Deadline = Deadline.now)
    (eventCalc: into[EventCalc[S, E]])
  : IO[Checked[Persisted[S, E]]] =
    persist(Persist(options, since)(eventCalc))

  @targetName("persist_rightNoKeys")
  final def persist[E <: NoKeyEvent](aggregateToEvents: S => IterableOnce[E])
  : IO[Checked[Persisted[S, E]]] =
    persist: aggregate =>
      Vector.from(aggregateToEvents(aggregate))
        .map(NoKey <-: _)

  @targetName("persist_one")
  final def persist[E <: Event](aggregateToEvent: S => MaybeTsKeyedEvent[E])
  : IO[Checked[Persisted[S, E]]] =
    persist: aggregate =>
      aggregateToEvent(aggregate) :: Nil

  @targetName("persist_right")
  final def persist[E <: Event](aggregateToEvents: S => IterableOnce[MaybeTsKeyedEvent[E]])
  : IO[Checked[Persisted[S, E]]] =
    persist: aggregate =>
      Right(aggregateToEvents(aggregate))

  @targetName("persist_noKeys")
  final def persist[E <: NoKeyEvent](aggregateToEvents: S => Checked[IterableOnce[E]])
  : IO[Checked[Persisted[S, E]]] =
    persist: aggregate =>
      aggregateToEvents(aggregate).map: events =>
        Vector.from(events).map(NoKey <-: _)

  final def persist[E <: Event](aggregateToEvents: S => Checked[IterableOnce[MaybeTsKeyedEvent[E]]])
  : IO[Checked[Persisted[S, E]]] =
    persistChecked()(aggregateToEvents)

  final def persist[E <: Event](eventCalc: EventCalc[S, E]): IO[Checked[Persisted[S, E]]] =
    persist(Persist(eventCalc))

  final def persistMultiple[E <: Event](eventCalcs: Seq[EventCalc[S, E]])
  : IO[IndexedSeq[Checked[Persisted[S, E]]]] =
    persistMultiple(fs2.Chunk.from(eventCalcs.map(Persist(_))))
      .map(_.asSeq)

  inline final def persist[E <: Event](persist: Persist[S, E]): IO[Checked[Persisted[S, E]]] =
    persistSingle(persist)

  final def persistOne[E <: Event](keyedEvent: MaybeTsKeyedEvent[E])
    : IO[Checked[(Stamped[KeyedEvent[E]], S)]] =
    persist[E]():
      EventCalc.pure(keyedEvent)
    .map(_ flatMap: persisted =>
      persisted.checkedSingle)

  final def persistKeyedEvents[E <: Event](
    options: CommitOptions = CommitOptions.default)
    (keyedEvents: IterableOnce[MaybeTsKeyedEvent[E]])
  : IO[Checked[Persisted[S, E]]] =
    persist(options):
      EventCalc.pure(keyedEvents)

  final def persistTransaction[E <: Event](aggregateToEvents: S => Checked[IterableOnce[MaybeTsKeyedEvent[E]]])
  : IO[Checked[Persisted[S, E]]] =
    persistChecked[E](Transaction)(aggregateToEvents)

  private final def persistChecked[E <: Event](
    options: CommitOptions = CommitOptions.default)
    (aggregateToEvents: S => Checked[IterableOnce[MaybeTsKeyedEvent[E]]])
  : IO[Checked[Persisted[S, E]]] =
    persist[E](options):
      EventCalc.checked: controllerState =>
        aggregateToEvents(controllerState)


object Journal:
  
  def isHaltedJournalProblem(problem: Problem): Boolean =
    problem.is(ServiceStoppedProblem) ||
      problem.is(JournalKilledProblem) ||
      problem.is(ClusterNodeHasBeenSwitchedOverProblem)
