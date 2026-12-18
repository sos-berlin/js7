package js7.base.time

import java.time.LocalTime.MIDNIGHT
import java.time.temporal.ChronoField.DAY_OF_WEEK
import java.time.{LocalDate, LocalDateTime, LocalTime, ZoneId, ZoneOffset, Duration as JDuration}
import js7.base.time.AdmissionPeriod.{DaySeconds, WeekSeconds}
import js7.base.time.AdmissionPeriodCalculator.*
import js7.base.time.JavaTime.extensions.*
import js7.base.time.ScalaTime.*
import js7.base.utils.ScalaUtils.syntax.*
import scala.collection.View
import scala.concurrent.duration.*
import scala.jdk.DurationConverters.ScalaDurationOps
import scala.math.Ordered.orderingToOrdered

sealed trait AdmissionPeriodCalculator:
  def admissionPeriod: AdmissionPeriod

  def dateOffset: JDuration

  def restriction: SchemeRestriction

  def hasAdmissionPeriodStartForDay(localDate: LocalDate)(using ZoneId): Boolean

  def toLocalInterval(local: LocalDateTime)(using ZoneId): Option[LocalInterval]

  def nextCalendarPeriodStart(local: LocalDateTime): Option[LocalDateTime]

  final def findLocalIntervals(from: LocalDateTime, until: LocalDateTime)(using ZoneId)
  : View[LocalInterval] =
    findLocalIntervals2(
      from = restriction.skipRestriction(from, dateOffset = dateOffset),
      until)

  private def findLocalIntervals2(from: LocalDateTime, until: LocalDateTime)(using ZoneId)
  : View[LocalInterval] =
    val first = toLocalInterval(from)
    View.from(first).concat:
      View.unfold(from): local =>
        for
          next <- nextCalendarPeriodStart(local) if local < next
          skipped = restriction.skipRestriction(next, dateOffset = dateOffset)
        yield
          (toLocalInterval(skipped) -> skipped) -> skipped
      .takeWhile: (maybeInterval, local) =>
        maybeInterval.fold(local < until)(_.startsBefore(until))
      .flatMap(_._1)
      // first may be duplicate with the first LocalInterval of the tail
      .dropWhile(first contains _)
    .filter:
      _.endsAfter(from)
    .flatMap:
      _.clip(restriction, dateOffset = dateOffset)


object AdmissionPeriodCalculator:
  private[time] val NoOffset: ZoneOffset = ZoneOffset.ofTotalSeconds(0)
  private val JEpsilon = FiniteDuration.Epsilon.toJava

  def apply(
    admissionPeriod: AdmissionPeriod,
    restriction: SchemeRestriction,
    dateOffset: FiniteDuration)
  : AdmissionPeriodCalculator =
    admissionPeriod match
      case period: DailyPeriod =>
        DailyPeriodCalculator(period, restriction, dateOffset.toJava)

      case period: WeekdayPeriod =>
        WeekdayPeriodCalculator(period, restriction, dateOffset.toJava)

      case period: MonthlyDatePeriod =>
        MonthlyDatePeriodCalculator(period, restriction, dateOffset.toJava)

      case period: MonthlyLastDatePeriod =>
        MonthlyLastDatePeriodCalculator(period, restriction, dateOffset.toJava)

      case period: MonthlyWeekdayPeriod =>
        MonthlyWeekdayPeriodCalculator(period, restriction, dateOffset.toJava)

      case period: MonthlyLastWeekdayPeriod =>
        MonthlyLastWeekdayPeriodCalculator(period, restriction, dateOffset.toJava)

      case period: SpecificDatePeriod =>
        SpecificDatePeriodCalculator(period, restriction, dateOffset.toJava)


  private[time] trait DayPeriodCalculator
  extends AdmissionPeriodCalculator:
    /** Start of the calendar period containing `local`, ignoring `dateOffset`. */
    protected def calendarPeriodStartWithoutDateOffset(local: LocalDateTime): LocalDateTime

    /** The calendar period may be something like a whole day, week or month. */
    private[time] final def calendarPeriodStart(local: LocalDateTime): LocalDateTime =
      calendarPeriodStartWithoutDateOffset(local.minus(dateOffset)).plus(dateOffset)

    // The day is compared without dateOffset, but the restriction (month) uses dateOffset.
    // This is harmless, because all callers use a dateOffset of 0.
    final def hasAdmissionPeriodStartForDay(localDate: LocalDate)(using ZoneId): Boolean =
      maybeAdmissionPeriodStart(LocalDateTime.of(localDate, MIDNIGHT))
        .exists: start =>
          localDate == start.toLocalDate && restriction.isUnrestricted(start, dateOffset)

    final def toLocalInterval(local: LocalDateTime)(using ZoneId): Option[LocalInterval] =
      val normalizedLocal = local//.normalize
      toLocalInterval1(calendarPeriodStart(normalizedLocal) - JEpsilon)
        .filter(_.contains(normalizedLocal))
        .orElse:
          // Overlap from last calendar period — TODO Caller should check overlap
          toLocalInterval1(normalizedLocal)

    private def toLocalInterval1(local: LocalDateTime): Option[LocalInterval] =
      maybeAdmissionPeriodStart(local).map(LocalInterval(_, duration))

    /** Duration of the admission period. */
    protected def duration: FiniteDuration

    /** None if the calendar period has no admission period start (like day 31 in April). */
    private[time] def maybeAdmissionPeriodStart(local: LocalDateTime): Option[LocalDateTime]

    override def toString =
      admissionPeriod.toString


  private[time] final class WeekdayPeriodCalculator(
    val admissionPeriod: WeekdayPeriod,
    val restriction: SchemeRestriction,
    val dateOffset: JDuration)
  extends DayPeriodCalculator:
    protected def duration =
      admissionPeriod.duration

    /** Monday 00:00 */
    def calendarPeriodStartWithoutDateOffset(local: LocalDateTime): LocalDateTime =
      LocalDateTime.of(
        local.toLocalDate.minusDays(local.get(DAY_OF_WEEK) - 1),
        MIDNIGHT)

    def nextCalendarPeriodStart(local: LocalDateTime) =
      Some(calendarPeriodStart(local).plusDays(7))

    private[time] def maybeAdmissionPeriodStart(local: LocalDateTime) =
      Some:
        LocalDateTime.ofEpochSecond(
          startOfWeek(local) + admissionPeriod.secondOfWeek,
          0,
          NoOffset)

  private[time] def startOfWeek(local: LocalDateTime): Long =
    local.toEpochSecond(NoOffset) - sinceStartOfWeek(local.toEpochSecond(NoOffset))

  private[time] def sinceStartOfWeek(secondsSinceLocalEpoch: Long): Long =
    val thursday = 3 // 1970-01-01 was a thursday
    (secondsSinceLocalEpoch + thursday * DaySeconds) % WeekSeconds


  private[time] final class DailyPeriodCalculator(
    val admissionPeriod: DailyPeriod,
    val restriction: SchemeRestriction,
    val dateOffset: JDuration)
  extends DayPeriodCalculator:
    protected def duration = admissionPeriod.duration

    /** Same day, 00:00 */
    def calendarPeriodStartWithoutDateOffset(local: LocalDateTime): LocalDateTime =
      LocalDateTime.of(local.toLocalDate, MIDNIGHT)

    def nextCalendarPeriodStart(local: LocalDateTime) =
      Some(calendarPeriodStart(local).plusDays(1))

    private[time] def maybeAdmissionPeriodStart(local: LocalDateTime) =
      Some:
        LocalDateTime.of(
          local.toLocalDate,
          LocalTime.ofSecondOfDay(admissionPeriod.secondOfDay))


  private[time] final class MonthlyDatePeriodCalculator(
    val admissionPeriod: MonthlyDatePeriod,
    val restriction: SchemeRestriction,
    val dateOffset: JDuration)
  extends DayPeriodCalculator:
    protected def duration = admissionPeriod.duration

    /** Same month, first day at 00:00. */
    def calendarPeriodStartWithoutDateOffset(local: LocalDateTime): LocalDateTime =
      startOfMonth(local)

    def nextCalendarPeriodStart(local: LocalDateTime) =
      Some(calendarPeriodStart(local).plusMonths(1))

    /** None if the month does not have the requested day. */
    private[time] def maybeAdmissionPeriodStart(local: LocalDateTime) =
      val a = startOfMonth(local).plusSeconds(admissionPeriod.secondOfMonth)
      (a.getMonth == local.getMonth) ? a


  private[time] final class MonthlyLastDatePeriodCalculator(
    val admissionPeriod: MonthlyLastDatePeriod,
    val restriction: SchemeRestriction,
    val dateOffset: JDuration)
  extends DayPeriodCalculator:
    protected def duration = admissionPeriod.duration

    /** Same month, first day at 00:00. */
    def calendarPeriodStartWithoutDateOffset(local: LocalDateTime): LocalDateTime =
      startOfMonth(local)

    def nextCalendarPeriodStart(local: LocalDateTime) =
      Some(calendarPeriodStart(local).plusMonths(1))

    private[time] def maybeAdmissionPeriodStart(local: LocalDateTime) =
      Some:
        startOfMonth(local)
          .plusMonths(1)
          .plusSeconds(admissionPeriod.lastSecondOfMonth)


  private[time] final class MonthlyWeekdayPeriodCalculator(
    val admissionPeriod: MonthlyWeekdayPeriod,
    val restriction: SchemeRestriction,
    val dateOffset: JDuration)
  extends DayPeriodCalculator:
    protected def duration = admissionPeriod.duration

    /** Same month, first day at 00:00. */
    def calendarPeriodStartWithoutDateOffset(local: LocalDateTime): LocalDateTime =
      startOfMonth(local)

    def nextCalendarPeriodStart(local: LocalDateTime) =
      Some(calendarPeriodStart(local).plusMonths(1))

    private[time] def maybeAdmissionPeriodStart(local: LocalDateTime): Option[LocalDateTime] =
      val startOfMonthSeconds = startOfMonth(local).toEpochSecond(NoOffset)
      val startOfMonthSinceMonday = sinceStartOfWeek(startOfMonthSeconds)
      val shiftWeek =
        if startOfMonthSinceMonday / DaySeconds > admissionPeriod.dayOfWeek then
          WeekSeconds
        else
          0
      val seconds = startOfMonthSeconds - startOfMonthSinceMonday + shiftWeek +
        admissionPeriod.secondOfWeeks
      Some(LocalDateTime.ofEpochSecond(seconds, 0, NoOffset))


  private[time] final class MonthlyLastWeekdayPeriodCalculator(
    val admissionPeriod: MonthlyLastWeekdayPeriod,
    val restriction: SchemeRestriction,
    val dateOffset: JDuration)
  extends DayPeriodCalculator:
    protected def duration = admissionPeriod.duration

    /** Same month, first day at 00:00. */
    def calendarPeriodStartWithoutDateOffset(local: LocalDateTime): LocalDateTime =
      startOfMonth(local)

    def nextCalendarPeriodStart(local: LocalDateTime) =
      Some(calendarPeriodStart(local).plusMonths(1))

    private[time] def maybeAdmissionPeriodStart(local: LocalDateTime) =
      val endOfMonthSecond = endOfMonth(local).toEpochSecond(NoOffset)
      val endOfMonthSinceMonday = sinceStartOfWeek(endOfMonthSecond)
      val shiftWeek = (endOfMonthSinceMonday / DaySeconds < admissionPeriod.dayOfWeek).toInt
      val second = endOfMonthSecond - endOfMonthSinceMonday +
        (admissionPeriod.shiftWeeks - shiftWeek) * WeekSeconds +
        admissionPeriod.secondOfWeek
      Some(LocalDateTime.ofEpochSecond(second, 0, NoOffset))


  private[time] final class SpecificDatePeriodCalculator(
    val admissionPeriod: SpecificDatePeriod,
    val restriction: SchemeRestriction,
    val dateOffset: JDuration)
  extends DayPeriodCalculator:
    private val localDateTime =
      LocalDateTime.ofEpochSecond(admissionPeriod.secondsSinceLocalEpoch, 0, NoOffset)

    protected def duration =
      admissionPeriod.duration

    def calendarPeriodStartWithoutDateOffset(ignore: LocalDateTime) =
      localDateTime

    def nextCalendarPeriodStart(local: LocalDateTime) =
      val next = localDateTime + dateOffset
      (local <= next) ? next

    private[time] def maybeAdmissionPeriodStart(local: LocalDateTime) =
      Some(localDateTime)


  private def startOfMonth(local: LocalDateTime): LocalDateTime =
    LocalDateTime.of(local.toLocalDate.withDayOfMonth(1), MIDNIGHT)

  private def endOfMonth(local: LocalDateTime): LocalDateTime =
    LocalDateTime.of(
      local.toLocalDate.withDayOfMonth(1).plusMonths(1).minusDays(1),
      MIDNIGHT)
