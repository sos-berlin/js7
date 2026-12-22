package js7.common.system.startup

import cats.effect.IO
import cats.effect.unsafe.IORuntime
import java.nio.file.Files.{exists, readString, writeString}
import js7.base.io.file.FileUtils.syntax.*
import js7.base.io.file.FileUtils.withTemporaryDirectory
import js7.base.test.OurTestSuite
import js7.base.thread.CatsBlocking.syntax.*
import js7.base.time.ScalaTime.*

final class JavaMainLockfileSupportTest extends OurTestSuite:

  private given IORuntime = ioRuntime

  private val pid = ProcessHandle.current.pid.toString

  "lock" - {
    "Lock file does not exist" in:
      withTemporaryDirectory("JavaMainLockfileSupportTest-"): dir =>
        val lockFile = dir / "LOCK"
        assert(!exists(lockFile))
        val result = JavaMainLockfileSupport.lock(lockFile, 0)(IO.pure(1)).await(99.s)
        assert(result == 1)
        assert(readString(lockFile) == pid)

    "Lock file contains a number" in:
      withTemporaryDirectory("JavaMainLockfileSupportTest-"): dir =>
        val lockFile = dir / "LOCK"
        writeString(lockFile, "1")
        val result = JavaMainLockfileSupport.lock(lockFile, 0)(IO.pure(1)).await(99.s)
        assert(result == 1)
        assert(readString(lockFile) == pid)

    "Lock file contains a longer number" in:
      withTemporaryDirectory("JavaMainLockfileSupportTest-"): dir =>
        val lockFile = dir / "LOCK"
        writeString(lockFile, "9999999999999999")
        val result = JavaMainLockfileSupport.lock(lockFile, 0)(IO.pure(1)).await(99.s)
        assert(result == 1)
        assert(readString(lockFile) == pid)
  }