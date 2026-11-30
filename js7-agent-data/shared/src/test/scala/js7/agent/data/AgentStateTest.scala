package js7.agent.data

import fs2.Stream
import io.circe.syntax.EncoderOps
import java.io.File.separator
import java.util.UUID
import js7.agent.data.AgentState.AgentMetaState
import js7.agent.data.event.AgentEvent.AgentDedicated
import js7.base.auth.UserId
import js7.base.circeutils.CirceUtils.{JsonStringInterpolator, RichCirceEither}
import js7.base.crypt.silly.SillySigner
import js7.base.monixlike.MonixLikeExtensions.toListL
import js7.base.problem.Checked.*
import js7.base.problem.Problem
import js7.base.test.OurAsyncTestSuite
import js7.base.time.ScalaTime.*
import js7.base.utils.{Base64UUID, SimplePattern}
import js7.base.web.Uri
import js7.data.agent.{AgentPath, AgentRunId}
import js7.data.calendar.{Calendar, CalendarPath}
import js7.data.cluster.ClusterEvent.ClusterNodesAppointed
import js7.data.cluster.{ClusterSetting, ClusterTiming}
import js7.data.controller.{ControllerId, ControllerRunId}
import js7.data.event.JournalEvent.{JournalEventsReleased, SnapshotTaken}
import js7.data.event.KeyedEvent.NoKey
import js7.data.event.{EventId, JournalId, SnapshotableState}
import js7.data.item.BasicItemEvent.{ItemAttachedToMe, ItemDetached, SignedItemAttachedToMe}
import js7.data.item.ItemRevision
import js7.data.job.{JobResource, JobResourcePath}
import js7.data.node.NodeId
import js7.data.order.Order.{Forked, Ready}
import js7.data.order.OrderEvent.{OrderAttachedToAgent, OrderForked}
import js7.data.order.{Order, OrderId}
import js7.data.orderwatch.OrderWatchEvent.ExternalOrderAppeared
import js7.data.orderwatch.{ExternalOrderName, FileWatch, OrderWatchPath}
import js7.data.state.EngineStateStatistics
import js7.data.subagent.{SubagentBundle, SubagentBundleId, SubagentId, SubagentItem}
import js7.data.value.expression.Expression.{NumericConstant, expr}
import js7.data.value.expression.{Expression, ExpressionParser}
import js7.data.workflow.position.*
import js7.data.workflow.position.BranchPath.syntax.*
import js7.data.workflow.position.syntax.*
import js7.data.workflow.{Workflow, WorkflowPath, WorkflowPathControl, WorkflowPathControlPath}
import js7.tester.CirceJsonTester.{removeJNull, testJson, testJsonDecoder}

/**
  * @author Joacim Zschimmer
  */
final class AgentStateTest extends OurAsyncTestSuite:

  private val subagentItem = SubagentItem(
    SubagentId("SUBAGENT"),
    AgentPath("AGENT"),
    Uri("https://localhost:0"),
    disabled = false,
    itemRevision = Some(ItemRevision(7)))

  "AgentMetaState" in:
    testJson(
      AgentMetaState(
        Seq(subagentItem.id, SubagentId("BACKUP")),
        AgentPath("AGENT"),
        AgentRunId(JournalId(UUID.fromString("00112233-4455-6677-8899-AABBCCDDEEFF"))),
        ControllerId("CONTROLLER"),
        Some(ControllerRunId(JournalId(Base64UUID.zero))),
        isUntouched = true),
      json"""{
      "directors": [ "SUBAGENT", "BACKUP" ],
      "agentPath": "AGENT",
      "agentRunId": "ABEiM0RVZneImaq7zN3u_w",
      "controllerId": "CONTROLLER",
      "controllerRunId": "AAAAAAAAAAAAAAAAAAAAAA",
      "isUntouched": true
    }""")

    testJsonDecoder(
      AgentMetaState(
        Seq(subagentItem.id),
        AgentPath("AGENT"),
        AgentRunId(JournalId(UUID.fromString("00112233-4455-6677-8899-AABBCCDDEEFF"))),
        ControllerId("CONTROLLER"),
        Some(ControllerRunId(JournalId(Base64UUID.zero))),
        isUntouched = false),
      json"""{
      "subagentId": "SUBAGENT",
      "agentPath": "AGENT",
      "agentRunId": "ABEiM0RVZneImaq7zN3u_w",
      "controllerId": "CONTROLLER",
      "controllerRunId": "AAAAAAAAAAAAAAAAAAAAAA"
    }""")

    testJsonDecoder(
      AgentMetaState(
        Nil,
        AgentPath("AGENT"),
        AgentRunId(JournalId(UUID.fromString("00112233-4455-6677-8899-AABBCCDDEEFF"))),
        ControllerId("CONTROLLER"),
        None,
        isUntouched = false),
      json"""{
      "agentPath": "AGENT",
      "agentRunId": "ABEiM0RVZneImaq7zN3u_w",
      "controllerId": "CONTROLLER"
    }""")

  private val subagentBundle = SubagentBundle(
    SubagentBundleId("BUNDLE"),
    Map(subagentItem.id -> NumericConstant(1)),
    itemRevision = Some(ItemRevision(7)))

  private val unsignedWorkflow = Workflow(WorkflowPath("UNSIGNED-v2.2-WORKFLOW") ~ "1.0", Nil)
  private val workflow = Workflow(WorkflowPath("WORKFLOW") ~ "1.0", Nil)
  private val unsignedJobResource = JobResource(JobResourcePath("UNSIGNED-v2.2-JOB-RESOURCE"))
  private val itemSigner = AgentState.toItemSigner(SillySigner.Default)
  private val signedWorkflow = itemSigner.sign(workflow)
  private val signedJobResource = itemSigner.sign(JobResource(JobResourcePath("JOBRESOURCE")))
  private val workflowPathControl = WorkflowPathControl(
    WorkflowPathControlPath(workflow.path), true, Set.empty, Some(ItemRevision(1)))

  private val calendar = Calendar(
    CalendarPath("CALENDAR"),
    dateOffset = 6.h,
    orderIdToDatePattern = "#([^#]+)#.*",
    periodDatePattern = "yyyy-MM-dd",
    Some(ItemRevision(1)))

  private val fileWatch = FileWatch(
    OrderWatchPath("FILE-WATCH-ID"),
    WorkflowPath("WORKFLOW"),
    AgentPath("AGENT"),
    ExpressionParser.parseExpression(s"'${separator}DIRECTORY'").orThrow,
    Some(SimplePattern("""\.csv""".r.pattern.pattern)),
    orderExpr = Some:
      expr"""{
         orderId: "#$$0#",
         planId: [ 'DailyPlan', now(format='yyyy-MM-dd') ]
      }""",
    None,
    3.s,
    Some(ItemRevision(7)))

  private val agentState = locally:
    val meta = AgentMetaState(
      Seq(subagentItem.id),
      AgentPath("AGENT"),
      AgentRunId(JournalId(UUID.fromString("00112233-4455-6677-8899-AABBCCDDEEFF"))),
      ControllerId("CONTROLLER"),
      None,
      isUntouched = false/*because there are items and orders*/)

    AgentState(
      EventId(1000),
      SnapshotableState.Standards.empty,
      AgentMetaState.empty,
      Map(
        WorkflowPathControlPath(workflow.path) -> workflowPathControl),
      Map.empty,
      Map.empty,
      Map.empty,
      Map.empty,
      EngineStateStatistics.empty
    ).applyKeyedEvents(Seq(
      JournalEventsReleased(UserId("USER"), 500L),
      AgentDedicated(
        meta.agentPath,
        Seq(subagentItem.id),
        meta.agentRunId,
        meta.controllerId,
        meta.controllerRunId),
      ItemAttachedToMe(subagentItem),
      ItemAttachedToMe(subagentBundle),
      ItemAttachedToMe(fileWatch),
      fileWatch.key <-: ExternalOrderAppeared(ExternalOrderName("/DIRECTORY/1.csv")),
      fileWatch.key <-: ExternalOrderAppeared(ExternalOrderName("/DIRECTORY/2.csv")),
      SignedItemAttachedToMe(signedJobResource),
      ItemAttachedToMe(calendar),
      SignedItemAttachedToMe(signedWorkflow),

      //COMPATIBLE with v2.2.2
      ItemAttachedToMe(unsignedJobResource),
      ItemAttachedToMe(unsignedWorkflow),

      OrderId("ORDER") <-:
        OrderAttachedToAgent(workflow.id /: Position(0), Order.Fresh(), agentPath = AgentPath("AGENT")))
    ).orThrow

  "isDedicated, isUntouched" - {
    "empty" in:
      assert(!AgentState.empty.isDedicated)

    "AgentState example" in:
      assert(agentState.isDedicated)
      assert(agentState.isTouched)

    "After snapshot" in:
      val afterSnapshot = AgentState.empty.applyKeyedEvent(SnapshotTaken).orThrow
      assert(!afterSnapshot.isDedicated)
      assert(!afterSnapshot.isTouched)

    val dedicated = AgentDedicated(
      AgentPath("A"),
      Seq(SubagentId("PRIMARY-SUBAGENT"), SubagentId("BACKUP-SUBAGENT")),
      AgentRunId(JournalId.random()),
      ControllerId("C"),
      Some(ControllerRunId(JournalId(Base64UUID.zero))))

    "AgentDedicated" in:
      val dedicatedState = AgentState.empty.applyKeyedEvent(dedicated).orThrow
      assert(dedicatedState.isDedicated)
      assert(!dedicatedState.isTouched)

    lazy val dedicatedState = AgentState.empty.applyKeyedEvent(dedicated).orThrow

    "Attaching an item clears isUntouched, and it is not set again" in:
      assert(!dedicatedState.isTouched)
      assert(!dedicatedState.applyKeyedEvent(SnapshotTaken).orThrow.isTouched)
      val workflow = Workflow.of(WorkflowPath("WORKFLOW") ~ "1.0")
      val attachedState = dedicatedState.applyKeyedEvent:
        NoKey <-: ItemAttachedToMe(workflow)
      .orThrow
      assert(attachedState.isTouched)
      val detached = attachedState.applyKeyedEvent:
        NoKey <-: ItemDetached(workflow.id, AgentPath("A"))
      .orThrow
      assert(detached.isTouched)

    "Attaching an order clears isUntouched" in:
      val withOrder = dedicatedState.applyKeyedEvent:
        OrderId("ORDER") <-: OrderAttachedToAgent((WorkflowPath("WORKFLOW") ~ "1.0") / Position(0), Order.Fresh(), agentPath = AgentPath("A"))
      .orThrow
      assert(withOrder.isTouched)

    "Attaching a passive cluster node clears isUntouched" in:
      val clusterSetting = ClusterSetting(
        Map(NodeId.primary -> Uri("http://A"), NodeId.backup -> Uri("http://B")),
        NodeId.primary,
        ClusterTiming(3.s, 10.s, 3.s),
        None)
      val clustered = dedicatedState.applyKeyedEvent:
        NoKey <-: ClusterNodesAppointed(clusterSetting)
      .orThrow
      assert(clustered.isTouched)
  }

  "estimatedSnapshotSize" in:
    assert(agentState.estimatedSnapshotSize == 14 /*20*/)
    val n = agentState.toSnapshotStream.compile.count
    assert(n == agentState.estimatedSnapshotSize)

  "Snapshot JSON" in:
    implicit val x = AgentState.snapshotObjectJsonCodec
    val jsons = agentState.toSnapshotStream.map(_.asJson).map(removeJNull).toListL
    assert(jsons == List(
      json"""{
        "TYPE": "JournalState",
        "userIdToReleasedEventId": {
          "USER": 500
        }
      }""",
      json"""{
        "TYPE": "AgentMetaState",
        "directors": [ "SUBAGENT" ],
        "agentPath": "AGENT",
        "agentRunId": "ABEiM0RVZneImaq7zN3u_w",
        "controllerId": "CONTROLLER",
        "isUntouched": false
      }""",
      json"""{
        "TYPE": "SubagentItemState",
        "subagentItem": {
          "id": "SUBAGENT",
          "agentPath": "AGENT",
          "uri": "https://localhost:0",
          "disabled": false,
          "itemRevision": 7
         },
         "couplingState": {
           "TYPE": "Reset",
           "reason": {
             "TYPE": "Fresh"
           }
         },
         "eventId": 0
      }""",
      json"""{
        "TYPE": "SubagentBundle",
        "id": "BUNDLE",
        "subagentToPriority": {
          "SUBAGENT": 1
        },
        "itemRevision": 7
      }""",
      json"""{
        "TYPE": "FileWatchState",
        "fileWatch": {
          "path": "FILE-WATCH-ID",
          "workflowPath": "WORKFLOW",
          "agentPath": "AGENT",
          "directoryExpr": "'${separator}DIRECTORY'",
          "pattern": "\\.csv",
          "orderExpr": "{orderId:\"#$$0#\", planId:['DailyPlan', now(format='yyyy-MM-dd')]}",
          "delay": 3,
          "itemRevision": 7
        }
      }""",
      json"""{
        "TYPE": "FileWatchState.File",
        "orderWatchPath": "FILE-WATCH-ID",
        "path": "${separator}DIRECTORY${separator}1.csv"
      }""",
      json"""{
        "TYPE": "FileWatchState.File",
        "orderWatchPath": "FILE-WATCH-ID",
        "path": "${separator}DIRECTORY${separator}2.csv"
      }""",
      json"""{
        "TYPE": "SignedItemAdded",
        "signed": {
          "string": "{\"TYPE\":\"JobResource\",\"path\":\"JOBRESOURCE\",\"variables\":{},\"env\":{}}",
          "signature": {
            "TYPE": "Silly",
            "signatureString": "SILLY-SIGNATURE"
          }
        }
      }""",
      json"""{
        "TYPE": "SignedItemAdded",
        "signed": {
          "string": "{\"TYPE\":\"Workflow\",\"path\":\"WORKFLOW\",\"versionId\":\"1.0\",\"instructions\":[]}",
          "signature": {
            "TYPE": "Silly",
            "signatureString": "SILLY-SIGNATURE"
          }
        }
      }""",
      json"""{
        "TYPE": "Workflow",
        "path": "UNSIGNED-v2.2-WORKFLOW",
        "versionId": "1.0",
        "instructions": []
      }""",
      json"""{
        "TYPE": "JobResource",
        "path": "UNSIGNED-v2.2-JOB-RESOURCE",
        "variables": {},
        "env": {}
      }""",
      json"""{
        "TYPE": "Calendar",
        "path": "CALENDAR",
        "dateOffset": 21600,
        "orderIdPattern": "#([^#]+)#.*",
        "periodDatePattern": "yyyy-MM-dd",
        "itemRevision": 1
      }""",
      json"""{
        "TYPE": "WorkflowPathControl",
        "path": "WORKFLOW",
        "suspended": true,
        "skip": [],
        "itemRevision": 1
      }""",
      json"""{
        "TYPE": "Order",
        "id": "ORDER",
        "workflowPosition": {
          "workflowId": {
            "path": "WORKFLOW",
            "versionId": "1.0"
          },
          "position": [ 0 ]
         },
        "state": {
          "TYPE": "Fresh"
        },
        "attachedState": {
          "TYPE": "Attached",
          "agentPath": "AGENT"
        }
      }""",
      //json"""{
      //  "TYPE" : "EventCount",
      //  "eventName" : "AgentDedicated",
      //  "count" : 1
      //}""",
      //json"""{
      //  "TYPE" : "EventCount",
      //  "eventName" : "ExternalOrderAppeared",
      //  "count" : 2
      //}""",
      //json"""{
      //  "TYPE" : "EventCount",
      //  "eventName" : "ItemAttachedToMe",
      //  "count" : 6
      //}""",
      //json"""{
      //  "TYPE" : "EventCount",
      //  "eventName" : "JournalEventsReleased",
      //  "count" : 1
      //}""",
      //json"""{
      //  "TYPE" : "EventCount",
      //  "eventName" : "OrderAttachedToAgent",
      //  "count" : 1
      //}""",
      //json"""{
      //  "TYPE" : "EventCount",
      //  "eventName" : "SignedItemAttachedToMe",
      //  "count" : 2
      //}"""
    ))

    AgentState.fromStream:
      Stream.iterable(jsons)
        .map(o => AgentState.snapshotObjectJsonCodec.decodeJson(o).toChecked.orThrow)
    .map: fromSnapshot =>
      val a = agentState.copy(eventId = 0)
      if fromSnapshot != a then  // Diff.compare do not uses our equals implementation
        fail("Eevent-build state differs from snapshot")
      else
        succeed

  "Unknown TYPE for snapshotObjectJsonCodec" in:
    assert(AgentState.snapshotObjectJsonCodec
      .decodeJson(json"""{ "TYPE": "UNKNOWN" }""").toChecked == Left(Problem(
      """JSON DecodingFailure at : Unexpected JSON {"TYPE": "UNKNOWN", ...} for """ +
         "js7.agent.data.AgentState.snapshotObjectJsonCodec: TypedJsonCodec[Object]")))

  "Unknown TYPE for keyedEventJsonCodec" in:
    assert(AgentState.keyedEventJsonCodec
      .decodeJson(json"""{ "TYPE": "UNKNOWN" }""").toChecked == Left(Problem(
      """JSON DecodingFailure at : Unexpected JSON {"TYPE": "UNKNOWN", ...} for """ +
        "js7.agent.data.AgentState.keyedEventJsonCodec: KeyedEventTypedJsonCodec[Event]")))

  "applyKeyedEvent" in:
    val orderId = OrderId("ORDER")
    val childOrderId = OrderId("ORDER") / "BRANCH"
    val workflow = Workflow.of(WorkflowPath("WORKFLOW") ~ "1.0")
    val agentPath = AgentPath("AGENT")
    var agentState = AgentState.empty
    val meta = AgentMetaState(
      Seq(subagentItem.id),
      AgentPath("AGENT"),
      AgentRunId(JournalId(UUID.fromString("11111111-2222-3333-4444-555555555555"))),
      ControllerId("CONTROLLER"),
      Some(ControllerRunId(JournalId(Base64UUID.zero))),
      isUntouched = false /*because there are items and orders*/)
    agentState = agentState.applyKeyedEvent(AgentDedicated(
      meta.agentPath,
      Seq(subagentItem.id),
      meta.agentRunId,
      meta.controllerId,
      meta.controllerRunId)).orThrow
    agentState = agentState.applyKeyedEvent(NoKey <-: ItemAttachedToMe(workflow)).orThrow
    agentState = agentState.applyKeyedEvent(NoKey <-: ItemAttachedToMe(unsignedJobResource)).orThrow
    agentState = agentState.applyKeyedEvent(NoKey <-: SignedItemAttachedToMe(signedWorkflow)).orThrow
    agentState = agentState
      .applyKeyedEvent(ItemAttachedToMe(WorkflowPathControl(
        WorkflowPathControlPath(workflow.path),
        suspended = true,
        itemRevision = Some(ItemRevision(1)))))
      .orThrow
    agentState = agentState.applyKeyedEvent(NoKey <-: SignedItemAttachedToMe(signedJobResource)).orThrow
    agentState = agentState.applyKeyedEvent(orderId <-:
        OrderAttachedToAgent(
          workflow.id /: Position(0), Order.Ready(), agentPath = agentPath))
      .orThrow
    agentState = agentState.applyKeyedEvent(orderId <-: OrderForked(Vector(OrderForked.Child("BRANCH", childOrderId))))
      .orThrow
    assert(agentState == AgentState(
      EventId.BeforeFirst,
      SnapshotableState.Standards.empty,
      meta.copy(isUntouched = false),
      Map(
        WorkflowPathControlPath(workflow.path) -> workflowPathControl),
      Map(
        orderId ->
          Order(orderId, workflow.id /: Position(0), Forked(Vector(Forked.Child("BRANCH", childOrderId))),
            attachedState = Some(Order.Attached(agentPath))),
        childOrderId ->
          Order(childOrderId, workflow.id /: (Position(0) / "fork+BRANCH" % 0), Ready(),
            attachedState = Some(Order.Attached(agentPath)), parent = Some(orderId))),
      Map(
        workflow.id -> workflow),
      Map(
        unsignedJobResource.path -> unsignedJobResource,
        signedJobResource.value.path -> signedJobResource.value),
      Map(
        signedJobResource.value.path -> signedJobResource,
        workflow.id -> signedWorkflow),
      EngineStateStatistics.empty/*(
        EventCounter(Map.empty(
          "AgentDedicated" -> 1,
          "ItemAttachedToMe" -> 3,
          "SignedItemAttachedToMe" -> 2,
          "OrderAttachedToAgent" -> 1,
          "OrderForked" -> 1)))*/))

  "keyToItem" in:
    assert(!agentState.keyToItem.contains(WorkflowPath("UNKNOWN") ~ "1"))
    assert(agentState.keyToItem.get(workflow.id) == Some(workflow))
    assert(agentState.keyToItem.get(unsignedJobResource.path) == Some(unsignedJobResource))
    assert(agentState.keyToItem.keys.toVector.sortBy(_.toString) ==
      Vector(
        unsignedWorkflow.id, workflow.id,
        unsignedJobResource.path, signedJobResource.value.path,
        calendar.path, fileWatch.path, subagentItem.id, subagentBundle.id,
        WorkflowPathControlPath(workflow.path),
      ).sortBy(_.toString))
