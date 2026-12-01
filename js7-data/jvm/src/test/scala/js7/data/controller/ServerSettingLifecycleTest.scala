package js7.data.controller

import js7.base.problem.Checked.Ops
import js7.base.test.OurTestSuite
import js7.base.time.ScalaTime.*
import js7.base.time.Timestamp
import js7.base.web.Uri
import js7.data.agent.AgentPath
import js7.data.event.KeyedEvent.NoKey
import js7.data.event.{Event, EventColl, KeyedEvent}
import js7.data.item.BasicItemEvent.{ItemAttachable, ItemAttached, ItemDeleted, ItemDeletionMarked, ItemDetachable, ItemDetached}
import js7.data.item.ItemRevision
import js7.data.item.UnsignedSimpleItemEvent.UnsignedSimpleItemAdded
import js7.data.server.{ServerSetting, ServerSettingPath, ServerSettingState}
import js7.data.subagent.{SubagentId, SubagentItem}

final class ServerSettingLifecycleTest extends OurTestSuite:

  private val subagentItem = SubagentItem(SubagentId("SUBAGENT"), AgentPath("AGENT"),
    Uri("http://localhost"), itemRevision = Some(ItemRevision(0)))
  private val serverPath = ServerSettingPath.subagent(subagentItem.id)

  private def withSubsequentEvents(
    controllerState: ControllerState,
    keyedEvents: KeyedEvent[Event]*)
  : (ControllerState, Seq[KeyedEvent[Event]]) =
    val coll = EventColl[ControllerState, Event](controllerState, Timestamp.now, 0.s)
      .add(keyedEvents).orThrow
    val result = ControllerStateExecutor.addSubsequentEvents(coll).orThrow
    result.aggregate -> result.keyedEventList.filter:
      case KeyedEvent(_, _: (UnsignedSimpleItemAdded | ItemDeleted)) => true
      case _ => false

  "ServerSetting is added and deleted along with the SubagentItem" in:
    val (s1, events1) = withSubsequentEvents(ControllerState.emptyForTest,
      NoKey <-: UnsignedSimpleItemAdded(subagentItem))
    assert(events1 == Seq(
      NoKey <-: UnsignedSimpleItemAdded(subagentItem),
      NoKey <-: UnsignedSimpleItemAdded(ServerSetting.initial(serverPath))))
    assert(s1.keyTo(ServerSettingState).contains(serverPath))

    val (s2, events2) = withSubsequentEvents(s1, NoKey <-: ItemDeleted(subagentItem.id))
    assert(events2 == Seq(
      NoKey <-: ItemDeleted(subagentItem.id),
      NoKey <-: ItemDeleted(serverPath)))
    assert(!s2.keyTo(ServerSettingState).contains(serverPath))

  "A SubagentItem detached before deletion: the ServerSetting is deleted immediately before it" in:
    val agentPath = subagentItem.agentPath
    val (s1, _) = withSubsequentEvents(ControllerState.emptyForTest,
      NoKey <-: UnsignedSimpleItemAdded(subagentItem),
      NoKey <-: ItemAttachable(subagentItem.id, agentPath),
      NoKey <-: ItemAttached(subagentItem.id, subagentItem.itemRevision, agentPath))
    assert(s1.keyTo(ServerSettingState).contains(serverPath))

    val (s2, _) = withSubsequentEvents(s1,
      NoKey <-: ItemDeletionMarked(subagentItem.id),
      NoKey <-: ItemDetachable(subagentItem.id, agentPath))
    assert(s2.keyTo(ServerSettingState).contains(serverPath)) // Still attached

    val (s3, events) = withSubsequentEvents(s2, NoKey <-: ItemDetached(subagentItem.id, agentPath))
    assert(events == Seq(
      NoKey <-: ItemDeleted(serverPath),
      NoKey <-: ItemDeleted(subagentItem.id)))
    assert(!s3.keyTo(ServerSettingState).contains(serverPath))

  "The user cannot add or delete a ServerSetting" in:
    val controllerState = ControllerState.emptyForTest
    assert(VerifiedUpdateItemsExecutor.execute(
      VerifiedUpdateItems(VerifiedUpdateItems.Simple(
        unsignedSimpleItems = Seq(ServerSetting(serverPath))), None),
      controllerState
    ).isLeft)
    assert(VerifiedUpdateItemsExecutor.execute(
      VerifiedUpdateItems(VerifiedUpdateItems.Simple(delete = Seq(serverPath)), None),
      controllerState
    ).isLeft)
