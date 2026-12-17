package js7.data.execution.workflow.instructions

import java.time.ZoneOffset.UTC
import java.time.{LocalTime, ZoneId}
import js7.base.test.OurTestSuite
import js7.base.time.JavaTimestamp.local
import js7.base.time.ScalaTime.*
import js7.base.time.TimestampForTests.ts
import js7.base.time.{AdmissionTimeScheme, DailyPeriod, MonthlyDatePeriod, TimeInterval, Timestamp}
import js7.data.execution.workflow.instructions.ScheduleCalculator.Do
import js7.data.order.CycleState
import js7.data.workflow.instructions.Schedule
import js7.data.workflow.instructions.Schedule.{Continuous, Periodic, Scheme, Ticking}
import scala.concurrent.duration.*

final class ScheduleCalculatorTest extends OurTestSuite, ScheduleTester:

  "Details" - {
    val schedule = Schedule(
      Seq(
        Scheme(
          AdmissionTimeScheme(Seq(DailyPeriod(LocalTime.parse("09:00"), duration = 2.h))),
          Periodic(1.h, Seq(5.minutes, 10.minutes))),
        Scheme(
          AdmissionTimeScheme(Seq(
            DailyPeriod(LocalTime.parse("15:07"), duration = 30.minutes),
            DailyPeriod(LocalTime.parse("12:00"), duration = 1.h))),
          Ticking(15.minutes))))

    val calculator = ScheduleCalculator(schedule, UTC, dateOffset = 6.h)

    "Periodic" - {
      val cs = CycleState(
        next = Timestamp.Epoch/*not used*/,
        end  = ts"2021-10-02T00:00:00Z",
        index = 0)

      "First cycle (OrderCyclingPrepared)" - {
        val initialCycleState = cs.copy(schemeIndex = -1)
        val first = cs.copy(index = 1, next = ts"2021-10-01T09:05:00Z")

        "now < first cycle start" in:
          assert(calculator.nextCycleState(initialCycleState, ts"2021-10-01T08:00:00Z") ==
            Some(first))

        "now == first cycle start" in:
          assert(calculator.nextCycleState(initialCycleState, ts"2021-10-01T09:05:00Z") ==
            Some(first))

        "now > first cycle start" in:
          assert(calculator.nextCycleState(initialCycleState, ts"2021-10-01T09:06:00Z") ==
            Some(first))

        "now == second cycle start" in:
          assert(calculator.nextCycleState(initialCycleState, ts"2021-10-01T09:10:00Z") ==
            Some(first.copy(
              next = ts"2021-10-01T09:10:00Z")))

        "now > second cycle start" in:
          assert(calculator.nextCycleState(initialCycleState, ts"2021-10-01T09:59:00Z") ==
            Some(first.copy(
              next = ts"2021-10-01T09:10:00Z")))

        "now >> second cycle start" in:
          assert(calculator.nextCycleState(initialCycleState, ts"2021-10-01T10:05:00Z") ==
            Some(first.copy(
              next = ts"2021-10-01T10:05:00Z")))
          assert(calculator.nextCycleState(initialCycleState, ts"2021-10-01T10:06:00Z") ==
            Some(first.copy(
              next = ts"2021-10-01T10:05:00Z")))
      }

      "Next cycle (OrderCycleFinished)" - {
        val last = cs.copy(index = 1, next = ts"2021-10-01T09:05:00Z")
        val next = cs.copy(index = 2, next = ts"2021-10-01T09:10:00Z")

        "now < first (only if clock has been manipulated)" in:
          assert(calculator.nextCycleState(last, ts"2021-10-01T08:00:00Z") == Some(next))

        "now == last next (zero execution time)" in:
          assert(calculator.nextCycleState(last, ts"2021-10-01T09:05:00Z") == Some(next))

        "now < next" in:
          assert(calculator.nextCycleState(last, ts"2021-10-01T09:09:00Z") == Some(next))

        "now == next" in:
          assert(calculator.nextCycleState(last, ts"2021-10-01T09:10:00Z") == Some(next))

        "now > next" in:
          assert(calculator.nextCycleState(last, ts"2021-10-01T09:30:00Z") == Some(next))

        "now >> next" in:
          assert(calculator.nextCycleState(last, ts"2021-10-01T10:05:00Z") ==
            Some(next.copy(next = ts"2021-10-01T10:05:00Z")))
          assert(calculator.nextCycleState(last, ts"2021-10-01T10:06:00Z") ==
            Some(next.copy(next = ts"2021-10-01T10:05:00Z")))

        "now >>> next" in:
          assert(calculator.nextCycleState(last, ts"2021-10-01T10:10:00Z") ==
            Some(next.copy(next = ts"2021-10-01T10:10:00Z")))
          assert(calculator.nextCycleState(last, ts"2021-10-01T10:11:00Z") ==
            Some(next.copy(next = ts"2021-10-01T10:10:00Z")))

        "At end of this scheme, change to next 12:00 Ticking scheme" in:
          val last = next.copy(next = ts"2021-10-01T10:10:00Z")
          assert(calculator.nextCycleState(last, ts"2021-10-01T10:11:00Z") ==
            Some(cs.copy(next = ts"2021-10-01T12:00:00Z", schemeIndex = 1, periodIndex = 1, index = 1)))
      }
    }

    "Ticking" - {
      val cycleState0 = CycleState(
        next = Timestamp.Epoch/*not used*/,
        end  = ts"2021-10-02T00:00:00Z",
        schemeIndex = 1,
        periodIndex = 1,
        index = 0)

      "First cycle (OrderCyclingPrepared)" - {
        val initialCycleState = cycleState0.copy(schemeIndex = -1)

        "now < first" in:
          val cs = calculator.nextCycleState(initialCycleState, ts"2021-10-01T11:00:00Z").get
          assert(cs == cycleState0.copy(next = ts"2021-10-01T12:00:00Z", index = 1))
          assert(calculator.onNextCycleIsDue(cs, now = ts"2021-10-01T11:59:59Z") ==
            Right(Do.KeepWaiting))
          assert(calculator.onNextCycleIsDue(cs, now = ts"2021-10-01T12:00:00Z") ==
            Right(Do.StartCycle()))

        "now == first" in:
          val cs = calculator.nextCycleState(initialCycleState, ts"2021-10-01T12:00:00Z").get
          assert(cs == cycleState0.copy(next = ts"2021-10-01T12:00:00Z", index = 1))

        "now > first" in:
          val cs = calculator.nextCycleState(initialCycleState, ts"2021-10-01T12:01:00Z").get
          assert(cs == cycleState0.copy(next = ts"2021-10-01T12:00:00Z", index = 1))

        "now >> first" in:
          val cs = calculator.nextCycleState(initialCycleState, ts"2021-10-01T12:11:00Z").get
          assert(cs == cycleState0.copy(next = ts"2021-10-01T12:00:00Z", index = 1))

        "now >>> first" in:
          val cs = calculator.nextCycleState(initialCycleState, ts"2021-10-01T12:59:00Z").get
          assert(cs == cycleState0.copy(next = ts"2021-10-01T12:45:00Z", index = 1))

      }

      "Second cycle (OrderCycleFinished)"/*Warum OrderCycleFinished???*/ - {
        val last = cycleState0.copy(next = ts"2021-10-01T12:00:00Z", index = 1)

        "now < first (only if clock has been manipulated)" in:
          val cs = calculator.nextCycleState(last, ts"2021-10-01T11:00:00Z").get
          assert(cs == cycleState0.copy(next = ts"2021-10-01T12:15:00Z", index = 2))

        "now == last next (zero execution time)" in:
          val cs = calculator.nextCycleState(last, ts"2021-10-01T12:00:00Z").get
          assert(cs == cycleState0.copy(next = ts"2021-10-01T12:15:00Z", index = 2))

        "now < next" in:
          val cs = calculator.nextCycleState(last, ts"2021-10-01T12:14:00Z").get
          assert(cs == cycleState0.copy(next = ts"2021-10-01T12:15:00Z", index = 2))

        "now == next" in:
          val cs = calculator.nextCycleState(last, ts"2021-10-01T12:15:00Z").get
          assert(cs == cycleState0.copy(next = ts"2021-10-01T12:15:00Z", index = 2))

        "now > next" in:
          val cs = calculator.nextCycleState(last, ts"2021-10-01T12:29:00Z").get
          assert(cs == cycleState0.copy(next = ts"2021-10-01T12:15:00Z", index = 2))

        "now >> next (1)" in:
          val cs = calculator.nextCycleState(last, ts"2021-10-01T12:30:00Z").get
          assert(cs == cycleState0.copy(next = ts"2021-10-01T12:30:00Z", index = 2))

        "now >> next (2)" in:
          val cs = calculator.nextCycleState(last, ts"2021-10-01T12:31:00Z").get
          assert(cs == cycleState0.copy(next = ts"2021-10-01T12:30:00Z", index = 2))

        "now >>> next (1)" in:
          val cs = calculator.nextCycleState(last, ts"2021-10-01T12:45:00Z").get
          assert(cs == cycleState0.copy(next = ts"2021-10-01T12:45:00Z", index = 2))

        "now >>> next (2)" in:
          val cs = calculator.nextCycleState(last, ts"2021-10-01T12:46:00Z").get
          assert(cs == cycleState0.copy(next = ts"2021-10-01T12:45:00Z", index = 2))

        "Second AdmissionPeriod (in same second Scheme)" in:
          val cs = calculator.nextCycleState(last, ts"2021-10-01T13:00:00Z").get
          assert(cs == cycleState0.copy(next = ts"2021-10-01T15:07:00Z", periodIndex = 0, index = 1))
      }

      "onNextCycleIsDue" - {
        val cs = cycleState0.copy(next = ts"2021-10-01T12:15:00Z", index = 1)

        "Too early OrderCycleStarted" in :
          assert(calculator.onNextCycleIsDue(cs, ts"2021-10-01T12:10:00Z") ==
            Right(Do.KeepWaiting))

        "Just in time OrderCycleStarted" in :
          assert(calculator.onNextCycleIsDue(cs, ts"2021-10-01T12:15:00Z") ==
            Right(Do.StartCycle()))

        "Late OrderCycleStarted" in :
          assert(calculator.onNextCycleIsDue(cs, ts"2021-10-01T12:29:59Z") ==
            Right(Do.StartCycle(None)))

        "Late OrderCycleStarted, missing one tick" in :
          assert(calculator.onNextCycleIsDue(cs, ts"2021-10-01T12:30:00Z") ==
            Right(Do.StartCycle(skipped = Some(15.minute))))

        "Late OrderCycleStarted, missing five ticks" in :
          assert(calculator.onNextCycleIsDue(cs, ts"2021-10-01T12:45:00Z") ==
            Right(Do.StartCycle(skipped = Some(2 * 15.minutes))))

        "End of Ticking period" in :
          assert(calculator.onNextCycleIsDue(cs, ts"2021-10-01T13:00:00Z") ==
            Right(Do.ChangeCycleState(cs.copy(
              periodIndex = 0,
              next = ts"2021-10-01T15:07:00Z"))))
      }
    }
  }

  "Daylight saving time change" - {
    given zoneId: ZoneId = ZoneId.of("Europe/Mariehamn")

    val schedule = Schedule(Seq(Scheme(
      AdmissionTimeScheme.allDay,
      Periodic(1.h, Seq(0.minute, 30.minute)))))

    val calculator = ScheduleCalculator(schedule, zoneId, dateOffset = 0.s)

    "Winter to summer" in:
      val times = calculator
        .simulate(TimeInterval(local("2021-03-28T02:30"), 24.h))
        .take(4)
        .map(_.next)
        .toSeq

      assert(times == Seq(
        local("2021-03-28T02:30"),
        local("2021-03-28T03:00"),
        local("2021-03-28T03:30"),
        local("2021-03-28T05:00")))  // Local clock has skipped an hour

      assert(times == Seq(
        ts"2021-03-28T00:30:00Z",
        ts"2021-03-28T01:00:00Z",
        ts"2021-03-28T01:30:00Z",
        ts"2021-03-28T02:00:00Z"))

    "Summer to winter" in:
      val times = calculator
        .simulate(TimeInterval(local("2021-10-31T02:30"), 24.h))
        .take(4)
        .map(_.next)
        .toSeq

      assert(times == Seq(
        local("2021-10-31T02:30"),
        local("2021-10-31T03:00"),
        local("2021-10-31T03:30"),
        local("2021-10-31T04:00")))

      assert(times == Seq(
        ts"2021-10-30T23:30:00Z",
        ts"2021-10-31T00:00:00Z",
        ts"2021-10-31T00:30:00Z",
        ts"2021-10-31T02:00:00Z"))  // An hour is skipped!!!
  }

  "Ticking in overlapping periods" - {
    "JS-2296: Same ticking period again" in:
      given zone: ZoneId = ZoneId.of("Europe/Mariehamn")

      val schedule = Schedule(Seq(Scheme(
        AdmissionTimeScheme(Seq(
          DailyPeriod(LocalTime.parse("10:00"), 1.h),
          DailyPeriod(LocalTime.parse("10:00"), 1.h))),
        Ticking(20.minutes))))

      val times = ScheduleCalculator(schedule, zone, dateOffset = 0.s)
        .simulate(TimeInterval(ts"2027-04-01T00:00:00Z", 24.h))
        .take(20).map(_.next).toSeq

      assert(times == Seq(
        local("2027-04-01T10:00:00"),
        local("2027-04-01T10:20:00"),
        local("2027-04-01T10:40:00")))

    "Ticking restarts at the start of a following period" in:
      given zone: ZoneId = ZoneId.of("Europe/Mariehamn")

      val schedule = Schedule(Seq(Scheme(
        AdmissionTimeScheme(Seq(
          DailyPeriod(LocalTime.parse("10:00"), 50.minutes),
          DailyPeriod(LocalTime.parse("11:05"), 30.minutes),
          DailyPeriod(LocalTime.parse("11:30"), 30.minutes))),
        Ticking(20.minutes))))

      val times = ScheduleCalculator(schedule, zone, dateOffset = 0.s)
        .simulate(
          TimeInterval(ts"2027-04-01T00:00:00Z", 24.h),
          actionDuration = 10.minutes)
        .take(20).map(_.next).toSeq

      assert(times == Seq(
        local("2027-04-01T10:00:00"),
        local("2027-04-01T10:20:00"),
        local("2027-04-01T10:40:00"),
        local("2027-04-01T11:05:00"),  // New period
        local("2027-04-01T11:25:00"),
        local("2027-04-01T11:30:00"),  // New period, late job (until 11:35) starts immediately
        local("2027-04-01T11:50:00"))) // Ticks 20 minutes after period's begin

    "Periodic with following periods" in:
      given zone: ZoneId = ZoneId.of("Europe/Mariehamn")

      val schedule = Schedule(Seq(Scheme(
        AdmissionTimeScheme(Seq(
          DailyPeriod(LocalTime.parse("10:00"), 1.h),
          DailyPeriod(LocalTime.parse("12:00"), 1.h),
          DailyPeriod(LocalTime.parse("12:00"), 1.h))),
        Periodic(1.h, Seq(5.minutes, 10.minutes)))))

      val times = ScheduleCalculator(schedule, zone, dateOffset = 0.s)
        .simulate(TimeInterval(ts"2027-04-01T00:00:00Z", 24.h))
        .take(20).map(_.next).toSeq

      assert(times == Seq(
        local("2027-04-01T10:05:00"),
        local("2027-04-01T10:10:00"),
        local("2027-04-01T12:05:00"),  // Identical periods do not repeat the cycles
        local("2027-04-01T12:10:00")))

    "Periodic with following period, while the previous cycle is late" in:
      given zone: ZoneId = ZoneId.of("Europe/Mariehamn")

      def times(schedule: Schedule): Seq[Timestamp] =
        ScheduleCalculator(schedule, zone, dateOffset = 0.s)
          .simulate(
            TimeInterval(ts"2027-04-01T00:00:00Z", 24.h),
            actionDuration = 35.minutes)
          .take(2).map(_.next).toSeq

      val following = Schedule(Seq(Scheme(
        AdmissionTimeScheme(Seq(
          DailyPeriod(LocalTime.parse("10:00"), 30.minutes),
          DailyPeriod(LocalTime.parse("10:30"), 30.minutes))),
        Periodic(30.minutes, Seq(0.s)))))

      val single = Schedule(Seq(Scheme(
        AdmissionTimeScheme(Seq(
          DailyPeriod(LocalTime.parse("10:00"), 1.h))),
        Periodic(30.minutes, Seq(0.s)))))

      assert(times(following) == Seq(
        local("2027-04-01T10:00:00"),
        local("2027-04-01T10:30:00")))  // Following period starts immediately, job is late
      assert(times(following) == times(single))

    "Monthly date periods for shorter months are merged" in:
      // Because february ends with its 29th day, later month days are mapped to this day,
      // yielding many (maybe overlapping) periods (no good behaviour, I think).
      given zone: ZoneId = ZoneId.of("Europe/Mariehamn")

      val schedule = Schedule(Seq(Scheme(
        AdmissionTimeScheme(Seq(
          MonthlyDatePeriod(28, LocalTime.parse("08:00"), 30.minutes),
          MonthlyDatePeriod(29, LocalTime.parse("09:00"), 30.minutes),
          MonthlyDatePeriod(30, LocalTime.parse("10:00"), 30.minutes),
          MonthlyDatePeriod(31, LocalTime.parse("11:00"), 30.minutes))),
        Ticking(10.minutes))))

      val times = ScheduleCalculator(schedule, zone, dateOffset = 0.s)
        .simulate(TimeInterval(ts"2027-02-27T19:30:00Z", 70 * 24.h))
        .take(100).map(_.next).toSeq

      assert(times == Seq(
        local("2027-02-28T08:00:00"), // 2027-02-28
        local("2027-02-28T08:10:00"),
        local("2027-02-28T08:20:00"),
        local("2027-02-28T09:00:00"), // mapped from 29th
        local("2027-02-28T09:10:00"),
        local("2027-02-28T09:20:00"),
        local("2027-02-28T10:00:00"), // mapped from 30th
        local("2027-02-28T10:10:00"),
        local("2027-02-28T10:20:00"),
        local("2027-02-28T11:00:00"), // mapped from 31th
        local("2027-02-28T11:10:00"),
        local("2027-02-28T11:20:00"),

        local("2027-03-28T08:00:00"), // 2027-03-28
        local("2027-03-28T08:10:00"),
        local("2027-03-28T08:20:00"),

        local("2027-03-29T09:00:00"), // 2027-03-29
        local("2027-03-29T09:10:00"),
        local("2027-03-29T09:20:00"),

        local("2027-03-30T10:00:00"), // 2027-03-30
        local("2027-03-30T10:10:00"),
        local("2027-03-30T10:20:00"),

        local("2027-03-31T11:00:00"), // 2027-03-31
        local("2027-03-31T11:10:00"),
        local("2027-03-31T11:20:00"),

        local("2027-04-28T08:00:00"), // 2027-04-28
        local("2027-04-28T08:10:00"),
        local("2027-04-28T08:20:00"),

        local("2027-04-29T09:00:00"), // 2027-04-29
        local("2027-04-29T09:10:00"),
        local("2027-04-29T09:20:00"),

        local("2027-04-30T10:00:00"), // 2027-04-30
        local("2027-04-30T10:10:00"),
        local("2027-04-30T10:20:00"),
        local("2027-04-30T11:00:00"), // mapped from 31th
        local("2027-04-30T11:10:00"),
        local("2027-04-30T11:20:00")))

      assert(times == Seq(
        ts"2027-02-28T06:00:00Z",  // 08:00 Europe/Mariehamn (winter time, UTC+2)
        ts"2027-02-28T06:10:00Z",
        ts"2027-02-28T06:20:00Z",
        ts"2027-02-28T07:00:00Z",  // 09:00
        ts"2027-02-28T07:10:00Z",
        ts"2027-02-28T07:20:00Z",
        ts"2027-02-28T08:00:00Z",  // 10:00
        ts"2027-02-28T08:10:00Z",
        ts"2027-02-28T08:20:00Z",
        ts"2027-02-28T09:00:00Z",  // 11:00
        ts"2027-02-28T09:10:00Z",
        ts"2027-02-28T09:20:00Z",

        ts"2027-03-28T05:00:00Z",  // 08:00 (summer time since 01:00Z, UTC+3)
        ts"2027-03-28T05:10:00Z",
        ts"2027-03-28T05:20:00Z",

        ts"2027-03-29T06:00:00Z",  // 09:00
        ts"2027-03-29T06:10:00Z",
        ts"2027-03-29T06:20:00Z",

        ts"2027-03-30T07:00:00Z",  // 10:00
        ts"2027-03-30T07:10:00Z",
        ts"2027-03-30T07:20:00Z",

        ts"2027-03-31T08:00:00Z",  // 11:00
        ts"2027-03-31T08:10:00Z",
        ts"2027-03-31T08:20:00Z",

        ts"2027-04-28T05:00:00Z",  // 08:00
        ts"2027-04-28T05:10:00Z",
        ts"2027-04-28T05:20:00Z",

        ts"2027-04-29T06:00:00Z",  // 09:00
        ts"2027-04-29T06:10:00Z",
        ts"2027-04-29T06:20:00Z",

        ts"2027-04-30T07:00:00Z",  // 10:00
        ts"2027-04-30T07:10:00Z",
        ts"2027-04-30T07:20:00Z",
        ts"2027-04-30T08:00:00Z",  // 11:00
        ts"2027-04-30T08:10:00Z",
        ts"2027-04-30T08:20:00Z"))

    "JS-2296: Monthly date periods for 30th and 31st, with same daily periods" in:
      // April has no 31st, so the 31st period is skipped in April (and not moved to April 30).
      // May has both the 30th and the 31st.
      given zone: ZoneId = ZoneId.of("Europe/Mariehamn")

      val schedule = Schedule(Seq(Scheme(
        AdmissionTimeScheme(Seq(
          MonthlyDatePeriod(30, LocalTime.parse("10:00"), 1.h),
          MonthlyDatePeriod(31, LocalTime.parse("10:00"), 1.h))),
        Ticking(20.minutes))))

      val times = ScheduleCalculator(schedule, zone, dateOffset = 0.s)
        .simulate(TimeInterval(ts"2027-04-01T00:00:00Z", 61 * 24.h))
        .take(20).map(_.next).toSeq

      assert(times == Seq(
        local("2027-04-30T10:00:00"),
        local("2027-04-30T10:20:00"),
        local("2027-04-30T10:40:00"),

        local("2027-05-30T10:00:00"),
        local("2027-05-30T10:20:00"),
        local("2027-05-30T10:40:00"),

        local("2027-05-31T10:00:00"),
        local("2027-05-31T10:20:00"),
        local("2027-05-31T10:40:00")))

      assert(times == Seq(
        ts"2027-04-30T07:00:00Z",  // 10:00 Europe/Mariehamn (summer time, UTC+3)
        ts"2027-04-30T07:20:00Z",
        ts"2027-04-30T07:40:00Z",

        ts"2027-05-30T07:00:00Z",  // 10:00
        ts"2027-05-30T07:20:00Z",
        ts"2027-05-30T07:40:00Z",

        ts"2027-05-31T07:00:00Z",  // 10:00
        ts"2027-05-31T07:20:00Z",
        ts"2027-05-31T07:40:00Z"))
  }

  "Continuous" - {
    "limit" - {
      "limit" in:
        given zone: ZoneId = ZoneId.of("Europe/Mariehamn")

        val schedule = Schedule(Seq(Scheme(
          AdmissionTimeScheme(Seq(
            MonthlyDatePeriod(1, LocalTime.parse("04:00"), 16.h))),
          Continuous(pause = 1.minute, limit = Some(2)))))

        val times = ScheduleCalculator(schedule, zone, dateOffset = 0.s)
          .simulate(
            TimeInterval(local("2027-04-01T00:00:00"), 70.days),
            actionDuration = 20.minutes)
          .take(20).map(_.next).toSeq

        assert(times == Seq(
          local("2027-04-01T04:00:00"), local("2027-04-01T04:21:00"),
          local("2027-05-01T04:00:00"), local("2027-05-01T04:21:00"),
          local("2027-06-01T04:00:00"), local("2027-06-01T04:21:00")))

      "limit counter is reset when the period changes" in:
        given zone: ZoneId = ZoneId.of("Europe/Mariehamn")

        val schedule = Schedule(Seq(Scheme(
          AdmissionTimeScheme(Seq(
            MonthlyDatePeriod(1, LocalTime.parse("04:00"), 1.h),
            MonthlyDatePeriod(1, LocalTime.parse("05:00"), 1.h))),
          Continuous(pause = 1.minute, limit = Some(2)))))

        val times = ScheduleCalculator(schedule, zone, dateOffset = 0.s)
          .simulate(
            TimeInterval(local("2027-04-01T00:00:00"), 70.days),
            actionDuration = 20.minutes)
          .take(8).map(_.next).toSeq

        // Each period is limited to two cycles. The counter restarts in each period and each month.
        assert(times == Seq(
          local("2027-04-01T04:00:00"),
          local("2027-04-01T04:21:00"),
          local("2027-04-01T05:00:00"), // New period, counter reset, no pause
          local("2027-04-01T05:21:00"),
          local("2027-05-01T04:00:00"), // New month, counter reset
          local("2027-05-01T04:21:00"),
          local("2027-05-01T05:00:00"),
          local("2027-05-01T05:21:00")))

      "pause = 0 yields Epoch, limit counter is nevertheless not reset within a period" in:
        given zone: ZoneId = ZoneId.of("Europe/Mariehamn")

        val schedule = Schedule(Seq(Scheme(
          AdmissionTimeScheme(Seq(
            MonthlyDatePeriod(1, LocalTime.parse("04:00"), 16.h))),
          Continuous(pause = 0.s, limit = Some(3)))))

        val times = ScheduleCalculator(schedule, zone, dateOffset = 0.s)
          .simulate(
            TimeInterval(local("2027-04-01T00:00:00"), 70.days),
            actionDuration = 20.minutes)
          .take(20).map(_.next).toSeq

        // Without pause, next is Epoch (start immediately). Each month has three cycles.
        assert(times == Seq(
          local("2027-04-01T04:00:00"), Timestamp.Epoch, Timestamp.Epoch,
          local("2027-05-01T04:00:00"), Timestamp.Epoch, Timestamp.Epoch,
          local("2027-06-01T04:00:00"), Timestamp.Epoch, Timestamp.Epoch))
    }

    "seamless periods and periods with gaps" in:
      given zone: ZoneId = ZoneId.of("Europe/Mariehamn")

      val schedule = Schedule(Seq(Scheme(
        AdmissionTimeScheme(Seq(
          MonthlyDatePeriod(1, LocalTime.parse("04:00"), 1.h),
          MonthlyDatePeriod(1, LocalTime.parse("05:00"), 1.h),
          MonthlyDatePeriod(1, LocalTime.parse("05:30"), 1.h))),
        Continuous(pause = 1.minute))))

      val times = ScheduleCalculator(schedule, zone, dateOffset = 0.s)
        .simulate(
          TimeInterval(local("2027-04-01T00:00:00"), 70.days),
          actionDuration = 20.minutes)
        .take(20).map(_.next).toSeq

      assert(times == Seq(
        local("2027-04-01T04:00:00"), // April
        local("2027-04-01T04:21:00"),
        local("2027-04-01T04:42:00"),
        local("2027-04-01T05:03:00"), // Continue seamlessly in next period
        local("2027-04-01T05:24:00"),
        local("2027-04-01T05:45:00"),
        local("2027-04-01T06:06:00"),
        local("2027-04-01T06:27:00"),
        local("2027-05-01T04:00:00"), // May
        local("2027-05-01T04:21:00"),
        local("2027-05-01T04:42:00"),
        local("2027-05-01T05:03:00"), // Continue seamlessly in next period
        local("2027-05-01T05:24:00"),
        local("2027-05-01T05:45:00"),
        local("2027-05-01T06:06:00"),
        local("2027-05-01T06:27:00"),
        local("2027-06-01T04:00:00"), // June
        local("2027-06-01T04:21:00"),
        local("2027-06-01T04:42:00"),
        local("2027-06-01T05:03:00")))

    "period with gap" in:
      given zone: ZoneId = ZoneId.of("Europe/Mariehamn")

      val schedule = Schedule(Seq(Scheme(
        AdmissionTimeScheme(Seq(
          MonthlyDatePeriod(1, LocalTime.parse("04:00"), 16.h/*20:00*/))),
        Continuous(pause = 7.h))))

      val times = ScheduleCalculator(schedule, zone, dateOffset = 0.s)
        .simulate(
          TimeInterval(local("2027-04-01T00:00:00"), 70.days),
          actionDuration = 1.h)
        .take(20).map(_.next).toSeq

      assert(times == Seq(
        local("2027-04-01T04:00:00"), local("2027-04-01T12:00:00"),
        local("2027-05-01T04:00:00"), local("2027-05-01T12:00:00"),
        local("2027-06-01T04:00:00"), local("2027-06-01T12:00:00")))
  }

  "ScheduleTester standard example" - {
    addStandardScheduleTests: (timeInterval, cycleDuration, zone, expected, onlyOnePeriod) =>
      import ScheduleTester.{dateOffset, schedule}
      val result = ScheduleCalculator(schedule, zone, dateOffset = dateOffset, onlyOnePeriod = onlyOnePeriod)
        .simulate(timeInterval, actionDuration = cycleDuration)
        .map(scheduled => scheduled.arrival -> scheduled.cycleState)
        .toSeq
      assert(result == expected)
  }

  "CycleState.empty" in:
    // CycleState.empty is only used when throwing an Order into a cycle block,
    // with a "cycle" BranchId without parameters. This should not be possible.
    implicit val zone: ZoneId = ZoneId.of("Europe/Mariehamn")
    val schedule = Schedule(Seq(Scheme(
      AdmissionTimeScheme.allDay,
      Periodic(1.h, Seq(1.minute)))))
    assert(ScheduleCalculator(schedule, zone, dateOffset = 0.s)
      .simulateWithCycleState(CycleState.empty, local("2024-03-25T12:00"), 24.h)
      .isEmpty)
