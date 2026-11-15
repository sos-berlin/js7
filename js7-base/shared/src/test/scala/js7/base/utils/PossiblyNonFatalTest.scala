package js7.base.utils

import js7.base.test.OurTestSuite
import scala.util.control.ControlThrowable

final class PossiblyNonFatalTest extends OurTestSuite:

  private val nonFatals = Seq(
    new RuntimeException,
    new Exception,
    new OutOfMemoryError,
    new StackOverflowError,
    new NoClassDefFoundError,
    new NoSuchMethodError,
    new ExceptionInInitializerError)

  private val interruptedOrControl = Seq(
    new InterruptedException,
    new ControlThrowable {})

  private val fatals = Seq(
    new InternalError,
    new UnknownError)

  "PossiblyNonFatal" in:
    for t <- nonFatals do assert(PossiblyNonFatal(t), t)
    for t <- interruptedOrControl ++ fatals do assert(!PossiblyNonFatal(t), t)
    assert(PossiblyNonFatal.unapply(new RuntimeException).isDefined)
    assert(PossiblyNonFatal.unapply(new InterruptedException).isEmpty)

  "RethrowableNonFatal" in:
    for t <- nonFatals ++ interruptedOrControl do assert(RethrowableNonFatal(t), t)
    for t <- fatals do assert(!RethrowableNonFatal(t), t)
    assert(RethrowableNonFatal.unapply(new InterruptedException).isDefined)
    assert(RethrowableNonFatal.unapply(new InternalError).isEmpty)
