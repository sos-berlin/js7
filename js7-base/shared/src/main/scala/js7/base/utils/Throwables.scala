package js7.base.utils

import js7.base.log.Logger

object Throwables:

  private val logger = Logger[this.type]

  /** Executes `body` and adds a thrown exception to `t` with `addSuppressed`.
    *
    * The caller is expected to rethrow `t`.
    * If suppression is not supported by `t`, the exception is logged.
    * An `InterruptedException` is added to `t`, too, and the thread is interrupted again,
    * so the interrupt is not lost.
    */
  def onExceptionAddSuppressed(t: Throwable)(body: => Unit): Unit =
    try
      body
    catch case RethrowableNonFatal(suppressed) if suppressed ne t =>
      if suppressed.isInstanceOf[InterruptedException] then
        Thread.currentThread.interrupt() // Don't lose the interrupt
      t.addSuppressed(suppressed)
      val suppresseds = t.getSuppressed
      if suppresseds.isEmpty || (suppresseds.last ne suppressed) then // Suppression disabled?
        logger.warn(
          s"While handling an exception, this second exception is suppressed: $suppressed\n" +
            s"Original exception is: $t",
          suppressed)
