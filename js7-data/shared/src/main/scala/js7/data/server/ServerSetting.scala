package js7.data.server

import io.circe.Codec
import js7.base.circeutils.CirceUtils.*
import js7.data.item.{ItemRevision, UnsignedItemPath, UnsignedSimpleItem, UnsignedSimpleItemPath}

/** A JS7 server, managed by the Controller.
  *
  * The item itself has no content. The server's TLS certificates are in the ServerSettingState.
  *
  * The Controller adds the ServerSetting of a Subagent with the SubagentItem,
  * and deletes it with the SubagentItem.
  * The ServerSetting of a Controller node is added when its first certificate is journaled.
  * A missing ServerSetting is also added when an event for it arrives
  * (for example after an upgrade).
  * The user cannot add, change or delete a ServerSetting. */
final case class ServerSetting(
  path: ServerSettingPath,
  itemRevision: Option[ItemRevision] = None)
extends UnsignedSimpleItem:

  protected type Self = ServerSetting

  val companion: ServerSetting.type = ServerSetting

  def rename(path: ServerSettingPath): ServerSetting =
    copy(path = path)

  def toInitialItemState: ServerSettingState =
    ServerSettingState(this)

  def withRevision(revision: Option[ItemRevision]): ServerSetting =
    copy(itemRevision = revision)


object ServerSetting extends UnsignedSimpleItem.Companion[ServerSetting]:
  val cls: Class[ServerSetting] = classOf[ServerSetting]

  type Key = ServerSettingPath
  def Key: UnsignedSimpleItemPath.Companion[ServerSettingPath] = ServerSettingPath

  override type Path = ServerSettingPath
  override val Path: UnsignedItemPath.Companion[ServerSettingPath] = ServerSettingPath

  type ItemState = ServerSettingState

  /** A new ServerSetting, to be added by the Controller. */
  def initial(path: ServerSettingPath): ServerSetting =
    ServerSetting(path, Some(ItemRevision.Initial))

  given jsonCodec: Codec.AsObject[ServerSetting] =
    deriveConfiguredCodec[ServerSetting]
