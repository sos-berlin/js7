package js7.base.system.startup

import js7.base.log.Logger
import js7.base.system.startup.StartUp.printlnWithClockIgnoringException
import js7.base.utils.PossiblyNonFatal

/**
  * @author Joacim Zschimmer
  */
object Halt:
  private val logger = Logger[this.type]

  def initialize(): Unit = {}

  def haltJava(msg: String, restart: Boolean, warnOnly: Boolean = false): Nothing =
    haltJava2(
      msg,
      exitCode = if restart then Js7ReturnCodes.HaltAndRestart else Js7ReturnCodes.Halt,
      warnOnly = warnOnly)

  private def haltJava2(msg: String, exitCode: Int, warnOnly: Boolean): Nothing =
    try
      try System.err.println()
      catch case PossiblyNonFatal(_) => {}

      printlnWithClockIgnoringException(msg)

      try if warnOnly then logger.warn(msg) else logger.error(msg)
      catch case PossiblyNonFatal(_) => {}

      try Logger.shutdown(fast = true)
      catch case PossiblyNonFatal(_) => {}
    finally
      // Halt in any case, even if a fatal Throwable has been thrown
      sys.runtime.halt(exitCode)
    throw new Error("sys.runtime.halt failed")
