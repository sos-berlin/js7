package js7.data.server

import js7.base.problem.{Checked, Problem}
import js7.base.problem.Checked.Ops
import js7.data.item.UnsignedSimpleItemPath
import js7.data.node.Js7ServerId
import js7.data.subagent.SubagentId

/** Identifies the ServerSetting of a Controller node or a Subagent.
  *
  * The string representation is the Js7ServerId's `toString`:
  * "Controller/primary", "Controller/secondary" or "Subagent:SUBAGENT-ID".
  * The Controller forms contain '/', a SubagentId cannot, so the forms are unambiguous.
  * The Provider and Proxy have no path (see the type of `serverId`). */
final case class ServerSettingPath(serverId: Js7ServerId.EngineServerId)
extends UnsignedSimpleItemPath:

  protected type Self = ServerSettingPath

  val companion: ServerSettingPath.type = ServerSettingPath

  lazy val string: String =
    serverId.toString


object ServerSettingPath extends UnsignedSimpleItemPath.Companion[ServerSettingPath]:
  type Item = ServerSetting

  private val PrimaryController = Js7ServerId.Controller.Primary.toString
  private val BackupController = Js7ServerId.Controller.Backup.toString
  /** The prefix of `Js7ServerId.Subagent`'s toString, which is the SubagentId's toString. */
  private val SubagentPrefix = SubagentId.pathTypeName + ":"

  val primaryController: ServerSettingPath = ServerSettingPath(Js7ServerId.Controller.Primary)
  val backupController: ServerSettingPath = ServerSettingPath(Js7ServerId.Controller.Backup)

  def subagent(subagentId: SubagentId): ServerSettingPath =
    ServerSettingPath(Js7ServerId.Subagent(subagentId))

  protected def unchecked(string: String): ServerSettingPath =
    checked(string).orThrow

  override def checked(string: String): Checked[ServerSettingPath] =
    string match
      case PrimaryController => Right(primaryController)
      case BackupController => Right(backupController)
      case _ if string.startsWith(SubagentPrefix) =>
        SubagentId.checked(string.stripPrefix(SubagentPrefix)).map(subagent)
      case _ =>
        Left(Problem(s"Invalid ServerSettingPath: $string"))
