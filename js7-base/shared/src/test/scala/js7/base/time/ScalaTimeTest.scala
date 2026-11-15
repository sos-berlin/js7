package js7.base.time

import js7.base.convert.As
import js7.base.test.OurTestSuite
import js7.base.time.ScalaTime.*
import org.scalatest.matchers.should.Matchers.*
import scala.annotation.nowarn
import scala.concurrent.duration.*

@nowarn("msg=Ambiguous literal")
final class ScalaTimeTest extends OurTestSuite:

  "ZeroDuration" in:
    assert(ZeroDuration.toString == "0 seconds")
    assert(Duration.Zero.toString == "0 days")

  "Duration" - {
    "Int.µs" in:
      assert(7.µs == Duration(7000, NANOSECONDS))

    "Long.µs" in:
      assert(7L.µs == Duration(7000, NANOSECONDS))

    "Int.ms" in:
      assert(7.ms == Duration(7, MILLISECONDS))

    "Long.ms" in:
      assert(7L.ms == Duration(7, MILLISECONDS))

    "Int.s" in:
      (7.s: Duration).toSeconds shouldEqual 7

    "Long.s" in:
      (7L.s: Duration).toMillis shouldEqual 7000

    "BigDecimal.s and toBigDecimal" in:
      List(
        BigDecimal(0) -> Duration.Zero,
        BigDecimal(1) -> 1.second,
        BigDecimal("0.001") -> 1.milliseconds,
        BigDecimal("9223372036.854775807") -> 9223372036854775807L.nanoseconds,
        BigDecimal("-9223372036.854775807") -> (-9223372036854775807L).nanoseconds)
      .foreach { case (bigDecimal, duration) =>
        assert(bigDecimal.s == duration)
        assert(bigDecimalToDuration(bigDecimal) == duration)
        assert(duration.toBigDecimalSeconds == bigDecimal)
      }
      assert(bigDecimalToDuration(BigDecimal("0.1112223334")) == 111222333.ns)
      intercept[IllegalArgumentException]:
        bigDecimalToDuration(BigDecimal("9223372036.854775808"))  // Long.MaxValue + 1

    "toDoubleSeconds" in:
      assert(0.s.toDoubleSeconds == 0.0)
      assert(1.s.toDoubleSeconds == 1.0)
      assert(1234.ms.toDoubleSeconds == 1.234)

    "Int.h" in:
      (7.h: Duration).toHours shouldEqual 7
      (7.h: Duration).toMillis shouldEqual (7*3600*1000)

    "Long.h" in:
      (7L.h: Duration).toHours shouldEqual 7
      (7L.h: Duration).toMillis shouldEqual (7*3600*1000)

    "randomDuration" in:
      val durations = (1 to 1000).map(_ => randomDuration(2.s))
      val min = durations.min
      val max = durations.max
      assert(min >= 0.s && min <= 100.ms)
      assert(max >= 1900.ms && min <= 2.s)

    "-Duration" in:
      assert(-7.s == Duration(-7, SECONDS))

    "Duration + Duration" in:
      (7.s + 2.ms: Duration).toMillis shouldEqual (7*1000 + 2)

    "Duration - Duration" in:
      (7.s - 2.ms: Duration).toMillis shouldEqual (7*1000 - 2)

    "Duration * Int" in:
      (7.s * 2).toMillis shouldEqual 14000

    "Duration / Int" in:
      (7.s / 2).toMillis shouldEqual 3500

    "Duration * BigDecimal" in:
      (3.s * BigDecimal("2.5")).toMillis shouldEqual 7500
      (3.s * 2.5).toMillis shouldEqual 7500

    "Duration / BigDecimal" in:
      (10.s / BigDecimal("2.5")).toMillis shouldEqual 4000
      (10.s / 2.5).toMillis shouldEqual 4000

    "FiniteDuration % FiniteDuration" in:
      (0.s % 2500.ms) shouldEqual 0.s
      (2500.ms % 2500.ms) shouldEqual 0.s
      (7.s % 2500.ms) shouldEqual 2.s
      (7345.ms % 2500.ms) shouldEqual 2345.ms
      (-7345.ms % 2500.ms) shouldEqual -2345.ms //?

    "Int * Duration" in:
      (3 * 7.s: Duration).toMillis shouldEqual (3 * 7*1000)

    "Long * Duration" in:
      (3L * 7.s: Duration).toMillis shouldEqual (3 * 7*1000)

    "min" in:
      assert((1.s min 2.s) == 1.s)
      assert((-1.s min -2.s) == -2.s)

    "max" in:
      assert((1.s max 2.s) == 2.s)
      assert((-1.s max -2.s) == -1.s)

    "show" in:
      assert(0.s.show == "0s")
      assert(Duration(1, NANOSECONDS).show == "1ns")
      assert(Duration(12, NANOSECONDS).show == "12ns")
      assert(Duration(123, NANOSECONDS).show == "123ns")

      assert(Duration(1_000, NANOSECONDS).show == "1µs")
      assert(Duration(1_200, NANOSECONDS).show == "1.2µs")
      assert(Duration(123_456, NANOSECONDS).show == "123.456µs")

      assert(Duration(1_000_000, NANOSECONDS).show == "1ms")
      assert(Duration(1_200_000, NANOSECONDS).show == "1.2ms")
      assert(Duration(1_230_000, NANOSECONDS).show == "1.23ms")
      assert(Duration(1_234_000, NANOSECONDS).show == "1.234ms")
      assert(Duration(1_234_500, NANOSECONDS).show == "1.2345ms")
      assert(Duration(1_234_560, NANOSECONDS).show == "1.23456ms")
      assert(Duration(1_234_567, NANOSECONDS).show == "1.234567ms")
      assert(Duration(12_000_000, NANOSECONDS).show == "12ms")
      assert(Duration(123_456_789, NANOSECONDS).show == "123.456789ms")
      assert(Duration(1_000_000_000, NANOSECONDS).show == "1s")
      assert(Duration(1_234_000_000, NANOSECONDS).show == "1.234s")
      assert(Duration(1_234_567_890, NANOSECONDS).show == "1.23456789s")
      assert(Duration(12_000_000_000L, NANOSECONDS).show == "12s")
      assert(Duration(59_999_999_999L, NANOSECONDS).show == "59.999999999s")
      assert(Duration(60_000_000_000L, NANOSECONDS).show == "1minute")
      assert(Duration(60_000_000_001L, NANOSECONDS).show == "00:01:00.000000001")
      assert(Duration(599_123_456_789L, NANOSECONDS).show == "00:09:59.123456789")
      assert(Duration(3599_999_999_999L, NANOSECONDS).show == "00:59:59.999999999")
      assert(Duration(3600_000_000_000L, NANOSECONDS).show == "1h")
      assert(Duration(3723_444_555_666L, NANOSECONDS).show == "01:02:03.444555666")
      assert(Duration(86_399_999_999_999L, NANOSECONDS).show == "23:59:59.999999999")
      assert(Duration(86_400_000_000_000L, NANOSECONDS).show == "1d")
      assert(Duration(86_400_000_000_001L, NANOSECONDS).show == "1d00:00:00.000000001")
      assert((100.days + 1.nanos).show == "100d00:00:00.000000001")
      assert(Long.MaxValue.nanoseconds.show == "106751d23:47:16.854775807")
      assert((Long.MinValue + 1).nanoseconds.show == "-106751d23:47:16.854775807")

    "msPretty" in:
      assert(0.s.msPretty == "0ms")
      assert(Duration(1, NANOSECONDS).msPretty == "1ns")
      assert(Duration(990, NANOSECONDS).msPretty == "0.99µs")
      assert(Duration(999, NANOSECONDS).msPretty == "1µs")
      assert(Duration(1, MICROSECONDS).msPretty == "1µs")
      assert(Duration(9, MICROSECONDS).msPretty == "9µs")
      assert(Duration(10, MICROSECONDS).msPretty == "0.01ms")
      assert(Duration(100, MICROSECONDS).msPretty == "0.1ms")
      assert(Duration(1, MILLISECONDS).msPretty == "1ms")
      assert(Duration(10, MILLISECONDS).msPretty == "10ms")
      assert(Duration(100, MILLISECONDS).msPretty == "100ms")
      assert(Duration(999000000, NANOSECONDS).msPretty == "999ms")
      assert(Duration(999900000, NANOSECONDS).msPretty == "1s")
      assert(Duration(999990000, NANOSECONDS).msPretty == "1s")
      assert(Duration(999999000, NANOSECONDS).msPretty == "1s")
      assert(Duration(999999900, NANOSECONDS).msPretty == "1s")
      assert(Duration(999999990, NANOSECONDS).msPretty == "1s")
      assert(Duration(999999999, NANOSECONDS).msPretty == "1s")
      assert(Duration(1, SECONDS).msPretty == "1s")

    "pretty" in:
      assert(0.s.pretty == "0s")
      assert(Duration(1, NANOSECONDS).pretty == "1ns")
      assert(Duration(2, NANOSECONDS).pretty == "2ns")
      assert(Duration(12, NANOSECONDS).pretty == "12ns")
      assert(Duration(23, NANOSECONDS).pretty == "23ns")
      assert(Duration(123, NANOSECONDS).pretty == "0.123µs")
      assert(Duration(234, NANOSECONDS).pretty == "0.23µs")
      assert(Duration(1234, NANOSECONDS).pretty == "1.23µs")
      assert(Duration(2345, NANOSECONDS).pretty == "2.3µs")
      assert(Duration(12_345, NANOSECONDS).pretty == "12.3µs")
      assert(Duration(23_456, NANOSECONDS).pretty == "23µs")
      assert(Duration(123_456, NANOSECONDS).pretty == "0.123ms")
      assert(Duration(234_567, NANOSECONDS).pretty == "0.23ms")
      assert(Duration(1234_567, NANOSECONDS).pretty == "1.23ms")
      assert(Duration(2345_678, NANOSECONDS).pretty == "2.3ms")
      assert(Duration(12_345_678, NANOSECONDS).pretty == "12.3ms")
      assert(Duration(23_456_789, NANOSECONDS).pretty == "23ms")
      assert(Duration(123_456_789, NANOSECONDS).pretty == "0.123s")
      assert(Duration(234_567_890L, NANOSECONDS).pretty == "0.23s")
      assert(Duration(1234_567_890, NANOSECONDS).pretty == "1.23s")
      assert(Duration(2345_678_901L, NANOSECONDS).pretty == "2.3s")
      assert(Duration(12_345_678_901L, NANOSECONDS).pretty == "12.3s")
      assert(Duration(23_456_789_012L, NANOSECONDS).pretty == "23s")
      assert(Duration(123_456_789_012L, NANOSECONDS).pretty == "123s")
      assert(Duration(234_567_890_123L, NANOSECONDS).pretty == "3:54min")
      assert(Duration(1234_567_890_123L, NANOSECONDS).pretty == "20:34min")
      assert(Duration(2345_678_901_234L, NANOSECONDS).pretty == "39:05min")
      assert(Duration(12_345_678_901_234L, NANOSECONDS).pretty == "3:25h")
      assert(10.ms.pretty == "10ms")
      assert((-10).ms.pretty == "-10ms")
      assert(Duration(12345678, NANOSECONDS).pretty == "12.3ms")
      assert(Duration(123456789, NANOSECONDS).pretty == "0.123s")
      assert(1.ms.pretty == "1ms")
      assert(12.ms.pretty == "12ms")
      assert(123.ms.pretty == "0.123s")
      assert(1230.ms.pretty == "1.23s")
      assert(1234.ms.pretty == "1.23s")
      assert(1239.ms.pretty == "1.24s")
      assert(1200.ms.pretty == "1.2s")
      assert(2900000000L.ns.pretty == "2.9s")
      assert(2990000000L.ns.pretty == "3s")
      assert(2999000000L.ns.pretty == "3s")
      assert(2999900000L.ns.pretty == "3s")
      assert(2999990000L.ns.pretty == "3s")
      assert(2999999000L.ns.pretty == "3s")
      assert(2999999900L.ns.pretty == "3s")
      assert(2999999990L.ns.pretty == "3s")
      assert(2999999999L.ns.pretty == "3s")
      assert(3000000001L.ns.pretty == "3s")
      assert(12345.ms.pretty == "12.3s")
      assert(123456.ms.pretty == "123s")
      assert(1.s.pretty == "1s")
      assert((-1).s.pretty == "-1s")
      assert(179.s.pretty == "179s")
      assert(180.s.pretty == "3min")
      assert(180001.ms.pretty == "3min")
      assert(181.s.pretty == "3:01min")
      assert((5*60+1).s.pretty == "5:01min")
      assert((-5*60-1).s.pretty == "-5:01min")
      assert((5*60*60).s.pretty == "5h")
      assert((5*60*60+1*60).s.pretty == "5:01h")
      assert((-5*60*60).s.pretty == "-5h")
      assert((71*60*60).s.pretty == "71h")
      assert((-71*60*60).s.pretty == "-71h")
      assert((72*60*60).s.pretty == "3days")
      assert((73*60*60).s.pretty == "3days1h")
      assert((-72*60*60).s.pretty == "-3days")
      assert((21*24*60*60).s.pretty == "21days")
      assert((-21*24*60*60).s.pretty == "-21days")
      assert((22*24*60*60).s.pretty == "3weeks")
      assert((-22*24*60*60).s.pretty == "-3weeks")
      //assert((365*24*60*60).s.pretty == "365days")
      //assert((-365*24*60*60).s.pretty == "-365days")
      //assert((366*24*60*60).s.pretty == "12~months")
      //assert((-366*24*60*60).s.pretty == "-12~months")
      //assert((3*365*24*60*60).s.pretty == "36~months")
      //assert((-3*365*24*60*60).s.pretty == "-36~months")
      //assert((3*366*24*60*60).s.pretty == "3~years")
      //assert((-3*366*24*60*60).s.pretty == "-3~years")
      assert(Long.MaxValue.nanoseconds.pretty == "292years")

    "toDecimalString" in:
      assert(0.s.toDecimalString == "0")
      assert(1.s.toDecimalString == "1")
      assert((-1).s.toDecimalString == "-1")
      assert(1500.ms.toDecimalString == "1.5")
      assert(4_000_000_000L.s.toDecimalString == "4000000000") // >100 years
      assert(Duration(1, NANOSECONDS).toDecimalString == "0.000000001")

    "parseDuration" in:
      intercept[IllegalArgumentException] { parseDuration(".1s") }
      intercept[IllegalArgumentException] { parseDuration(".1") }
      assert(parseDuration("0") == 0.s)
      assert(parseDuration("123") == 123.s)
      assert(parseDuration("0.123") == 123.ms)
      assert(parseDuration("123s") == 123.s)
      assert(parseDuration("0.123s") == 123.ms)
      //assert(parseDuration("PT0.123S") == 123.ms)
      //assert(parseDuration("1m") == 60.s)
      //assert(parseDuration("1h2m3s") == 1.h + 2*60.s + 3.s)
      intercept[IllegalArgumentException] { parseDuration("1d") }
      //assert(parseDuration("P1d") == 24 * 3600.s)
      assert(parseDuration("1") == 1.s)
      assert(parseDuration("9223372036.854775807") == Duration(9223372036854775807L, NANOSECONDS))
      assert(parseDuration("9223372036854ms") == 9223372036854L.ms)
      assert(parseDuration("9223372036854.775µs") == Duration(9223372036854775L, NANOSECONDS))
      intercept[ArithmeticException] { parseDuration("1.2345µs") }

    "Duration < Duration" in:
      assert(!(7.s < 2.s))
      assert(!(7.s <= 2.s))
      assert(7.s > 2.s)
      assert(7.s >= 2.s)
      assert(2.s < 7.s)
      assert(2.s <= 7.s)
      assert(!(2.s > 2.s))
      assert(2.s >= 2.s)
      assert(!(7.s < 7.s))
      assert(7.s <= 7.s)

    "StringAsDuration" in:
      val conv = implicitly[As[String, FiniteDuration]]
      intercept[IllegalArgumentException] { conv("") }
      intercept[IllegalArgumentException] { conv("1 s") }
      intercept[IllegalArgumentException] { conv("3 minutes") }  // HOCON format is not supported
      assert(conv("1.234") == 1234.ms)  // This is in contrast to HOCON which assumes a bare number means milliseconds
      assert(conv("1s") == 1.s)
      assert(conv("123.456789s") == 123456789.µs)
      //assert(conv("3m") == 3*60.s)
      //assert(conv("PT1H1S") == 3601.s)

    "StringAsDurationOption" in:
      val conv = implicitly[As[String, Option[FiniteDuration]]]
      intercept[IllegalArgumentException] { conv("1 s") }
      intercept[IllegalArgumentException] { conv("something") }
      assert(conv("") == None)
      assert(conv("never") == None)
      assert(conv("eternal") == None)
      assert(conv("1s") == Some(1.s))
      assert(conv("123.456789s") == Some(123456789.µs))
      //assert(conv("PT1H1S") == Some(3601.s))
  }

  "FiniteDuration" - {
    "isZero" in:
      assert(Duration.Zero.isZero)
      assert(new FiniteDuration(0, NANOSECONDS).isZero)
      assert(!1.s.isZero)

    "isPositive" in:
      assert(!Duration.Zero.isPositive)
      assert(!new FiniteDuration(0, NANOSECONDS).isPositive)
      assert(1.s.isPositive)
      assert(!(-1).s.isPositive)

    "isZeroOrBelow" in:
      assert(Duration.Zero.isZeroOrBelow)
      assert(new FiniteDuration(0, NANOSECONDS).isZeroOrBelow)
      assert(!1.s.isZeroOrBelow)
      assert((-1).s.isZeroOrBelow)

    "isZeroOrAbove" in:
      assert(Duration.Zero.isZeroOrAbove)
      assert(new FiniteDuration(0, NANOSECONDS).isZeroOrAbove)
      assert(1.s.isZeroOrAbove)
      assert(!(-1).s.isZeroOrAbove)

    "isNegative" in:
      assert(!Duration.Zero.isNegative)
      assert(!new FiniteDuration(0, NANOSECONDS).isNegative)
      assert((-1).s.isNegative)
      assert(!1.s.isNegative)

    "withMillis" in:
      assert(1.s.withMillis(0) == 1.s)
      assert(-1.s.withMillis(0) == -1.s)
      assert(123999999.µs.withMillis(456) == 123456.ms)
      assert(-123999999.µs.withMillis(456) == -123456.ms)

    "toBigDecimalSeconds" in:
      assert(FiniteDuration(1234, NANOSECONDS).toBigDecimalSeconds == BigDecimal("0.000001234"))
      assert(FiniteDuration(-1234, NANOSECONDS).toBigDecimalSeconds == BigDecimal("-0.000001234"))
      assert(FiniteDuration(1234, MICROSECONDS).toBigDecimalSeconds == BigDecimal("0.001234"))
      assert(FiniteDuration(-1234, MICROSECONDS).toBigDecimalSeconds == BigDecimal("-0.001234"))
      assert(FiniteDuration(1234, MILLISECONDS).toBigDecimalSeconds == BigDecimal("1.234"))
      assert(FiniteDuration(-1234, MILLISECONDS).toBigDecimalSeconds == BigDecimal("-1.234"))
      assert(FiniteDuration(1234, SECONDS).toBigDecimalSeconds == BigDecimal("1234"))
      assert(FiniteDuration(-1234, SECONDS).toBigDecimalSeconds == BigDecimal("-1234"))
      assert(FiniteDuration(1, MINUTES).toBigDecimalSeconds == BigDecimal("60"))
      assert(FiniteDuration(-1, MINUTES).toBigDecimalSeconds == BigDecimal("-60"))
      assert(FiniteDuration(1, HOURS).toBigDecimalSeconds == BigDecimal("3600"))
      assert(FiniteDuration(-1, HOURS).toBigDecimalSeconds == BigDecimal("-3600"))
      assert(FiniteDuration(1, DAYS).toBigDecimalSeconds == BigDecimal("86400"))
      assert(FiniteDuration(-1, DAYS).toBigDecimalSeconds == BigDecimal("-86400"))

      assert(FiniteDuration(Long.MaxValue, NANOSECONDS).toBigDecimalSeconds == BigDecimal("9223372036.854775807"))

    "roundUpToNext" in:
      assert(7.ms.roundUpToNext(0.s) == 7.ms)
      assert(7.ms.roundUpToNext(-1.s) == 7.ms)
      assert(0.s.roundUpToNext(1.s) == 0.s)
      assert(1.ns.roundUpToNext(1.s) == 1.s)
      assert(1000.ns.roundUpToNext(1.µs) == 1.µs)
      assert(1001.ns.roundUpToNext(1.µs) == 2.µs)
      assert(1999.ns.roundUpToNext(1.µs) == 2.µs)
      assert(2000.ns.roundUpToNext(1.µs) == 2.µs)
      assert(1234.ns.roundUpToNext(10.ns) == 1240.ns)

      assert(-1.ns.roundUpToNext(1.µs) == -1.µs)
      assert(-999.ns.roundUpToNext(1.µs) == -1.µs)
      assert(-1000.ns.roundUpToNext(1.µs) == -1.µs)
      assert(-1999.ns.roundUpToNext(1.µs) == -2.µs)
      assert(-2000.ns.roundUpToNext(1.µs) == -2.µs)
      assert(-1234.ns.roundUpToNext(10.ns) == -1240.ns)

    "roundToDigits" in:
      assert(1234.ms.roundToDigits(1) == 1.s)
      assert(1234.ms.roundToDigits(2) == 1200.ms)
      assert(1234.ms.roundToDigits(3) == 1230.ms)
      assert(1234.ms.roundToDigits(4) == 1234.ms)
      assert(1234.ms.roundToDigits(5) == 1234.ms)

      assert(123.µs.roundToDigits(1) == 100.µs)
      assert(123.µs.roundToDigits(2) == 120.µs)
      assert(123.µs.roundToDigits(3) == 123.µs)
      assert(123.µs.roundToDigits(4) == 123.µs)

      assert(9876.ms.roundToDigits(-1) == 10.s)
      assert(9876.ms.roundToDigits(0) == 10.s)
      assert(9876.ms.roundToDigits(1) == 10.s)
      assert(9876.ms.roundToDigits(2) == 9900.ms)
      assert(9876.ms.roundToDigits(3) == 9880.ms)
      assert(9876.ms.roundToDigits(4) == 9876.ms)
      assert(9876.ms.roundToDigits(5) == 9876.ms)
  }

  "RichDeadline" - {
    "hasElapsed" in:
      assert((Deadline.now - 1.s).hasElapsed)

    "elapsed" in:
      assert((Deadline.now - 2.s).elapsed > 1.s)

    "elapsedOrZero" in:
      assert((Deadline.now + 2.s).elapsed < -1.s)
      assert((Deadline.now + 2.s).elapsedOrZero == 0.s)
      assert((Deadline.now - 2.s).elapsedOrZero > 1.s)

    "timeLeftOrZero" in:
      assert((Deadline.now - 2.s).timeLeft < -1.s)
      assert((Deadline.now - 2.s).timeLeftOrZero == 0.s)
      assert((Deadline.now + 2.s).timeLeftOrZero > 1.s)

    "toTimestamp" in:
      val a = Deadline.now + 10.seconds
      val ts = a.toTimestamp
      assert(ts >= Timestamp.now + 9.seconds &&
        ts <= Timestamp.now + 11.seconds)
  }

  "Timestamp" - {
    "Timestamp + Duration" in:
      (Timestamp.ofEpochMilli(7) + 2.ms: Timestamp) shouldEqual Timestamp.ofEpochMilli(7 + 2)

    "Timestamp - Duration" in:
      (Timestamp.ofEpochMilli(7) - 2.ms: Timestamp) shouldEqual Timestamp.ofEpochMilli(7 - 2)

    "Timestamp - Timestamp" in:
      (Timestamp.ofEpochMilli(7) - Timestamp.ofEpochMilli(2): Duration) shouldEqual Duration(7 - 2, MILLISECONDS)

    "Timestamp max Timestamp" in:
      Timestamp.ofEpochMilli(1).max(Timestamp.ofEpochMilli(2)) shouldEqual Timestamp.ofEpochMilli(2)

    "Timestamp min Timestamp" in:
      Timestamp.ofEpochMilli(1).min(Timestamp.ofEpochMilli(2)) shouldEqual Timestamp.ofEpochMilli(1)

    "roundTo" in:
      assert(Timestamp.parse("2015-01-01T12:01:01.499Z").roundTo(1.s) == Timestamp.parse("2015-01-01T12:01:01Z"))
      assert(Timestamp.parse("2015-01-01T12:01:01.500Z").roundTo(1.s) == Timestamp.parse("2015-01-01T12:01:02Z"))
      assert(Timestamp.parse("2015-01-01T12:01:29.999Z").roundTo(60.s) == Timestamp.parse("2015-01-01T12:01:00Z"))
      assert(Timestamp.parse("2015-01-01T12:01:30Z"    ).roundTo(60.s) == Timestamp.parse("2015-01-01T12:02:00Z"))

    "roundDownTo" in:
      assert(Timestamp.parse("2015-01-01T12:01:01.499Z").roundDownTo(1.s) == Timestamp.parse("2015-01-01T12:01:01Z"))
      assert(Timestamp.parse("2015-01-01T12:01:01.500Z").roundDownTo(1.s) == Timestamp.parse("2015-01-01T12:01:01Z"))
      assert(Timestamp.parse("2015-01-01T12:01:29.999Z").roundDownTo(60.s) == Timestamp.parse("2015-01-01T12:01:00Z"))
      assert(Timestamp.parse("2015-01-01T12:01:30Z"    ).roundDownTo(60.s) == Timestamp.parse("2015-01-01T12:01:00Z"))
  }
