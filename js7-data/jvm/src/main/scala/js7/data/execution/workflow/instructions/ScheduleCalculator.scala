package js7.data.execution.workflow.instructions

import java.time.ZoneOffset.UTC
import java.time.{LocalDateTime, ZoneId}
import js7.base.problem.Checked
import js7.base.time.AdmissionTimeSchemeForJavaTime.*
import js7.base.time.JavaTimestamp.specific.*
import js7.base.time.Problems.PeriodCrossesProductionDayBoundaryProblem
import js7.base.time.ScalaTime.*
import js7.base.time.{JavaTimestamp, Timestamp}
import js7.base.utils.ScalaUtils.syntax.*
import js7.data.execution.workflow.instructions.ScheduleCalculator.*
import js7.data.order.CycleState
import js7.data.workflow.instructions.Schedule
import js7.data.workflow.instructions.Schedule.{Continuous, Periodic, Ticking}
import org.jetbrains.annotations.TestOnly
import scala.concurrent.duration.*

final class ScheduleCalculator private(
  schedule: Schedule, zone: ZoneId, dateOffset: FiniteDuration, onlyOnePeriod: Boolean)
extends ScheduleSimulator:

  private given ZoneId = zone

  def check: Seq[PeriodCrossesProductionDayBoundaryProblem] =
    schedule.check(dateOffset)

  /** Call this when cycling starts and after a cycle has finished.
    * @return The next CycleState or None when cycling ends
    */
  def nextCycleState(cycleState: CycleState, now: Timestamp): Option[CycleState] =
    nextCycle(now, cycleState).flatMap: (schemeIndex, periodIndex, next, isNewPeriod) =>
      val periodChanges = !cycleState.isInitial
        && (schemeIndex != cycleState.schemeIndex || periodIndex != cycleState.periodIndex)
      !(onlyOnePeriod && periodChanges) ?
        cycleState.copy(
          schemeIndex = schemeIndex,
          periodIndex = periodIndex,
          // Reset the index when the period changes (seamless or after a gap)
          index = if periodChanges || isNewPeriod then 1 else cycleState.index + 1,
          next = next)

  /** Call this just before the next scheduled cycle should start.
    * @return What to do
    */
  def onNextCycleIsDue(cycleState: CycleState, now: Timestamp): Checked[Do] =
    for scheme <- schedule.schemes.checked(cycleState.schemeIndex) yield
      val skipped = scheme.repeat match
        case Ticking(tickDuration) =>
          // When at start of a cycle ticks have been missed, we must adjust cycleState.next.
          val skippedTicks = (now - cycleState.next).toMillis / tickDuration.toMillis
          (skippedTicks max 0) * tickDuration
        case _ =>
          ZeroDuration
      val next = cycleState.next + skipped

      if now < next then
        Do.KeepWaiting
      else if scheme.admissionTimeScheme.isPermitted(now, dateOffset) then
        Do.StartCycle(skipped.isPositive ? skipped)
      else
        nextCycleState(cycleState, now) match
          case None => Do.EndCycling
          case Some(cs) => Do.ChangeCycleState(cs)

  private def nextCycle(now: Timestamp, cycleState: CycleState)
  : Option[(schemeIndex: Int, periodIndex: Int, next: Timestamp, isNewPeriod: Boolean)] =
    schedule.schemes.view.zipWithIndex
      .flatMap: (scheme, schemeIndex) =>
        scheme.admissionTimeScheme.findTimeIntervals(now, until = cycleState.end, dateOffset)
          // For each current or next (periodIndex, TimeInterval) in Schemes
          .flatMap: (periodIndex, interval) =>
            val lastScheduledCycleStart = cycleState.next max interval.start
            val end = cycleState.end min interval.end
            val isFirst = schemeIndex != cycleState.schemeIndex ||
              scheme.repeat.match
                case _: Continuous =>
                  // interval.start is compared with (next max now), because Continuous may have
                  // set cycleState.next to Epoch.
                  interval.start > (cycleState.next max now) ||
                    // A period change starts a new cycle.
                    periodIndex != cycleState.periodIndex
                case _ =>
                  // A period starting after cycleState.next restarts the cycle, even if the
                  // previous cycle is still executing (a late job starts immediately).
                  // A period that has already started at cycleState.next continues the cycle,
                  // even if it is another (overlapping or identical) period (JS-2296).
                  interval.start > cycleState.next

            scheme.repeat.match
              case periodic: Periodic =>
                nextPeriod(periodic, lastScheduledCycleStart, now, isFirst = isFirst, end)

              case Ticking(tickDuration) =>
                Some:
                  val ticks = (now - lastScheduledCycleStart).toMillis / tickDuration.toMillis
                  if ticks > 0 then // Late?
                    lastScheduledCycleStart + ticks * tickDuration
                  else
                    lastScheduledCycleStart + tickDuration * (!isFirst).toInt

              case Continuous(pause, limit) =>
                // The pause is skipped only for the first cycle of a scheme or when the interval
                // starts after now (a gap). Seamless periods keep the pause.
                // (The index is reset separately whenever the period changes.)
                val isFirstContinuous =
                  schemeIndex != cycleState.schemeIndex || interval.start > now
                // The limit counter restarts when the period changes
                val counter = if isFirst || isFirstContinuous then 0 else cycleState.index
                limit.forall(counter < _).thenSome:
                  val next = (now max interval.start) + pause * (!isFirstContinuous).toInt
                  if next <= now then Timestamp.Epoch else next
            .filter(_ < end)
            .map: next =>
              (schemeIndex, periodIndex, next, isFirst)
      // Select earliest TimeInterval
      .minByOption((_, _, next, _) => next)

  private def nextPeriod(periodic: Periodic,
    last: Timestamp, now: Timestamp, isFirst: Boolean, end: Timestamp)
  : Option[Timestamp] =
    import periodic.{offsets, period}
    val scheduleMillis = offsets.view.map(_.toMillis)
    val p = period.toMillis
    val localMilli = last.toZonedDateTime.toLocalDateTime.toInstant(UTC).toEpochMilli
    val localPeriodStart = localMilli / p * p
    val localMilliOfPeriod = localMilli % p

    // Slow???
    val nextTimestamps = Iterator.from(0)
      .flatMap(i => scheduleMillis.map(_ + i * p))
      .filter: t =>
        if isFirst then
          t >= localMilliOfPeriod
        else
          t > localMilliOfPeriod
      .map: nextMilli =>
        val localEpochMilli = localPeriodStart + nextMilli
        val localDateTime = LocalDateTime.ofEpochSecond(
          localEpochMilli / 1000,
          (localEpochMilli % 1000).toInt,
          UTC)
        JavaTimestamp.ofInstant(localDateTime.atZone(zone).toInstant)
      .takeWhile(_ < end)
      .toVector

    // If late, select the latest time before now (and don't catch up the earlier lost times),
    // other select the earliest time (after now)
    nextTimestamps.view.filter(_ <= now).maxOption.orElse(nextTimestamps.minOption)


object ScheduleCalculator:

  @TestOnly
  def apply(schedule: Schedule, zone: ZoneId, dateOffset: FiniteDuration,
    onlyOnePeriod: Boolean = false)
  : ScheduleCalculator =
    checked(schedule, zone, dateOffset, onlyOnePeriod).orThrow

  def checked(
    schedule: Schedule,
    zone: ZoneId,
    dateOffset: FiniteDuration,
    onlyOnePeriod: Boolean = false)
  : Checked[ScheduleCalculator] =
    Right(new ScheduleCalculator(schedule, zone, dateOffset, onlyOnePeriod))


  enum Do:
    case KeepWaiting
    case StartCycle(skipped: Option[FiniteDuration] = None)
    case ChangeCycleState(cycleState: CycleState)
    case EndCycling
