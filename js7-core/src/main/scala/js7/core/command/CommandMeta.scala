package js7.core.command

import js7.base.auth.SimpleUser
import js7.base.scalasource.ScalaSourceLocation
import js7.base.utils.ScalaUtils.syntax.*
import js7.base.version.Version
import org.jetbrains.annotations.TestOnly

/** @param clientVersion The client's version, if known from the Session. */
final case class CommandMeta(
  user: SimpleUser,
  source: String,
  clientVersion: Option[Version] = None):
  override def toString = s"$user${source.nonEmpty ?? s"($source)"}"


object CommandMeta:

  def system(source: String): CommandMeta =
    CommandMeta(SimpleUser.System, source = source)

  @TestOnly
  def test(using loc: ScalaSourceLocation): CommandMeta =
    CommandMeta(SimpleUser.Test, source = loc.toString)

  @TestOnly
  def test(source: String): CommandMeta =
    CommandMeta(SimpleUser.Test, source = source)

