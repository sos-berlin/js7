package js7.common.utils

import js7.base.log.Logger
import js7.base.time.ScalaTime.*
import js7.base.utils.ScalaUtils.syntax.*
import js7.base.utils.RethrowableNonFatal
import scala.concurrent.duration.*
import scala.concurrent.duration.Deadline.now
import scala.util.control.NonFatal
import scala.util.{Failure, Try}

/**
  * @author Joacim Zschimmer
  */
object Exceptions:
  private val logger = Logger[this.type]

  def repeatUntilNoException[A](timeout: FiniteDuration, delayNext: FiniteDuration)(body: => A): A =
    repeatUntilNoException(deadline = now + timeout, delayNext)(body)

  def repeatUntilNoException[A](deadline: Deadline, delayNext: FiniteDuration)(body: => A): A =
    var tried = Try(body)
    while tried.isFailure && deadline.hasTimeLeft() do
      sleep(delayNext min deadline.timeLeftOrZero)
      tried = Try(body)
    tried.get

  private type LogFunction = (=> String, Throwable) => Unit

  def ignoreException[A](log: LogFunction)(body: => A): Try[A] =
    Try:
      body
    .recoverWith:
      case NonFatal(t)  =>
        log(s"Ignoring exception $t", t)
        Failure(t)

  def logException[A](log: LogFunction)(body: => A): A =
    try 
      body
    catch
      case RethrowableNonFatal(t) =>
        log(t.toString, t)
        throw t

  def wrapException[A](message: => String)(body: => A): A =
    try 
      body
    catch case NonFatal(t) =>
      throw new RuntimeException(s"$message: ${t.toSimplifiedString}", t)
