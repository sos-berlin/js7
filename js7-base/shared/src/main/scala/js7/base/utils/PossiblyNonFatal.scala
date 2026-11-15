package js7.base.utils

import js7.base.utils.ScalaUtils.syntax.*
import scala.annotation.nowarn
import scala.util.control.ControlThrowable

/** For a catch handler which swallows the Throwable and continues.
  *
  * Matches more than Scala's [[scala.util.control.NonFatal]], for some emergency cases:
  *   - `OutOfMemoryError` and `StackOverflowError`
  *   - `LinkageError` like `NoClassDefFoundError`, `NoSuchMethodError` or
  *     `ExceptionInInitializerError`, which should not affect further processing.
  *
  * Like `NonFatal`, does not match
  *   - other `VirtualMachineError`s (like `InternalError`) and `ThreadDeath`,
  *   - `InterruptedException`, because the interrupt must not be swallowed,
  *   - `ControlThrowable`, because it is used for control flow (like `boundary`/`break`).
  *
  * @see [[RethrowableNonFatal]] for a catch handler which rethrows the Throwable.
  */
object PossiblyNonFatal:

  def apply(t: Throwable): Boolean =
    t match
      case _: OutOfMemoryError => true
      case _: StackOverflowError => true
      case _: VirtualMachineError => false
      case _: ThreadDeath @nowarn("cat=deprecation") => false
      case _: InterruptedException => false
      case _: ControlThrowable => false
      case _ => true

  /**
    * Returns Some(t) if PossiblyNonFatal(t) == true, otherwise None
    */
  def unapply(t: Throwable): Option[Throwable] =
    apply(t) ? t


/** For a catch handler which (logs or cleans up and) rethrows the Throwable.
  *
  * Like [[PossiblyNonFatal]], but matches also `InterruptedException` and `ControlThrowable`,
  * because the catch handler is expected to rethrow it.
  */
object RethrowableNonFatal:

  def apply(t: Throwable): Boolean =
    t match
      case _: InterruptedException => true
      case _: ControlThrowable => true
      case _ => PossiblyNonFatal(t)

  /**
    * Returns Some(t) if RethrowableNonFatal(t) == true, otherwise None
    */
  def unapply(t: Throwable): Option[Throwable] =
    apply(t) ? t
