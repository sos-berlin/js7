package js7.base.time

import cats.effect.IO
import cats.effect.unsafe.Scheduler
import js7.base.catsutils.CatsEffectExtensions.fromFutureDummyCancelable
import js7.base.test.OurAsyncTestSuite
import js7.base.time.ScalaTime.*
import js7.base.time.TimestampForTests.ts
import js7.base.utils.Atomic
import js7.base.utils.Atomic.extensions.*
import scala.concurrent.Promise
import scala.concurrent.duration.*

final class ClockCheckingTest extends OurAsyncTestSuite:

  "An alarm scheduled while an earlier alarm is due but not yet fired" in:
    // Scheduler#sleep may run a due task synchronously, re-entering ClockChecking#scheduleNext.
    // The outer scheduleNext must not replace the timer set by the recursive call.
    val scheduler = new SyncWhenDueScheduler(ioRuntime.scheduler)
    val clock = AlarmClock(Some(1.minute))(using scheduler)
    // Callbacks must not block: they run in the IORuntime's threads, even under ClockChecking's lock
    val aFired = Promise[Unit]()
    val bFired = Promise[Unit]()
    IO:
      clock.scheduleAt(clock.now() + 1.s, "A")(aFired.trySuccess(()))
      scheduler.jump(1.s) // Now, A is due, but its timer has not yet fired
      clock.scheduleAt(clock.now() + 50.ms, "B")(bFired.trySuccess(()))
    .productR:
      IO.fromFutureDummyCancelable(IO(aFired.future)).timeout(9.s)
    .productR:
      IO.fromFutureDummyCancelable(IO(bFired.future)).timeout(9.s)
    .guarantee:
      IO(clock.stop())
    .as(succeed)

  "Clock is moved forward while ticking" - {
    // The clock ticks every minute. The alarm is 150s away, so ticks check the clock.
    // TestScheduler provides virtual time and allows moving the clock hands (resetNow),
    // while the monotonic clock continues undisturbed.
    val start = ts"2021-01-01T00:00:00Z"

    "Forward 50s: the alarm fires at its scheduled time" in:
      val scheduler = TestScheduler(start, ioRuntime)
      val clock = AlarmClock(Some(1.minute))(using scheduler)
      try
        @volatile var firedAt: Option[Timestamp] = None
        clock.scheduleAt(start + 150.s, "ALARM"):
          firedAt = Some(clock.now())

        scheduler.resetNow(start + 50.s) // Move the clock hands
        scheduler.tick(59.s) // Now 00:01:49
        assert(firedAt.isEmpty)

        scheduler.tick(1.s) // Now 00:01:50, the tick corrects the timer to 00:02:30
        assert(firedAt.isEmpty)

        scheduler.tick(39.s) // Now 00:02:29
        assert(firedAt.isEmpty)

        scheduler.tick(1.s) // Now 00:02:30
        assert(firedAt == Some(start + 150.s))
      finally
        clock.stop()

    "Forward 70s: the alarm fires at its scheduled time" in:
      val scheduler = TestScheduler(start, ioRuntime)
      val clock = AlarmClock(Some(1.minute))(using scheduler)
      try
        @volatile var firedAt: Option[Timestamp] = None
        clock.scheduleAt(start + 150.s, "ALARM"):
          firedAt = Some(clock.now())

        scheduler.resetNow(start + 70.s) // Move the clock hands
        scheduler.tick(59.s) // Now 00:02:09
        assert(firedAt.isEmpty)

        scheduler.tick(1.s) // Now 00:02:10, the tick corrects the timer to 00:02:30
        assert(firedAt.isEmpty)

        scheduler.tick(19.s) // Now 00:02:29
        assert(firedAt.isEmpty)

        scheduler.tick(1.s) // Now 00:02:30
        assert(firedAt == Some(start + 150.s))
      finally
        clock.stop()

    "Forward 130s, the alarm is due before the next tick: the tick fires the alarm late" in:
      val scheduler = TestScheduler(start, ioRuntime)
      val clock = AlarmClock(Some(1.minute))(using scheduler)
      try
        @volatile var firedAt: Option[Timestamp] = None
        clock.scheduleAt(start + 150.s, "ALARM"):
          firedAt = Some(clock.now())

        scheduler.resetNow(start + 130.s) // Move the clock hands
        scheduler.tick(20.s) // Now 00:02:30, the alarm is due, but no tick has noticed it
        assert(firedAt.isEmpty)

        scheduler.tick(39.s) // Now 00:03:09
        assert(firedAt.isEmpty)

        scheduler.tick(1.s) // Now 00:03:10, the first tick after moving the clock fires the alarm
        assert(firedAt == Some(start + 190.s))
      finally
        clock.stop()
  }


private final class SyncWhenDueScheduler(underlying: Scheduler) extends Scheduler:
  private val offsetMillis = Atomic(0L)

  def jump(duration: FiniteDuration): Unit =
    offsetMillis += duration.toMillis

  def sleep(delay: FiniteDuration, task: Runnable): Runnable =
    if delay <= Duration.Zero then
      task.run()
      () => ()
    else
      underlying.sleep(delay, task)

  def nowMillis(): Long =
    underlying.nowMillis() + offsetMillis.get()

  def monotonicNanos(): Long =
    underlying.monotonicNanos() + offsetMillis.get() * 1_000_000
