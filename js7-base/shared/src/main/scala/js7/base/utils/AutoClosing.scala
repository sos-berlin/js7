package js7.base.utils

import java.util.Objects.requireNonNull
import js7.base.log.Logger
import js7.base.utils.Throwables.onExceptionAddSuppressed
import scala.util.control.{ControlThrowable, NonFatal}

// TODO Use scala.util.Using instead of this
/** Wie java try(AutoCloseable), aber für alle Klassen mit close().
  * @author Joacim Zschimmer */
object AutoClosing:

  private val logger = Logger[this.type]

  def multipleAutoClosing[M[X] <: Iterable[X], A <: AutoCloseable, B](resources: M[A])
    (body: resources.type => B)
  : B =
    autoClosing(new Closer): closer =>
      for o <- resources do closer.register(o)
      body(resources)

  /** Wie Java 7 try-with-resource */
  def autoClosing[A <: AutoCloseable, B](resource: A)(body: resource.type => B): B =
    val result = closeOnError(resource):
      body(resource)
    resource.close()
    result

  /** Closes the resource only after a non-fatal error (RethrowableNonFatal).
    * After a fatal error (like an OutOfMemoryError or a LinkageError), the resource is
    * deliberately not closed, because closing it may itself fail or block in a damaged JVM. */
  final def closeOnError[A <: AutoCloseable, B](closeable: A)(body: => B): B =
    requireNonNull(closeable)
    try body
    catch case RethrowableNonFatal(t) =>
      closeAfterError(closeable, t)
      throw t

  private def closeAfterError[A <: AutoCloseable](resource: A, t: Throwable): Unit =
    t match
      case NonFatal(_) | _: ControlThrowable => // Normal exception
      case _ => logger.error(t.toString, t)
    onExceptionAddSuppressed(t):
      resource.close()


  object syntax:
    extension [A <: AutoCloseable](autoCloseable: A)
      /** Close `this` after use. */
      def use[B](body: A => B): B =
        autoClosing(autoCloseable)(body)
