package js7.data.subagent

import io.circe.generic.semiauto.deriveCodec
import io.circe.{Codec, Decoder, Encoder}
import js7.base.circeutils.CirceUtils.deriveConfiguredCodec
import js7.base.circeutils.ScalaJsonCodecs.{FiniteDurationJsonDecoder, FiniteDurationJsonEncoder}
import js7.base.circeutils.typed.{Subtype, TypedJsonCodec}
import js7.base.crypt.Signed
import js7.base.io.process.ProcessSignal
import js7.base.io.process.ProcessSignal.SIGTERM
import js7.base.log.CorrelIdWrapped
import js7.base.problem.Checked
import js7.base.time.ScalaTime.*
import js7.base.time.Timestamp
import js7.base.utils.ScalaUtils.functionCallToString
import js7.base.utils.ScalaUtils.syntax.*
import js7.base.utils.{Big, ScalaUtils}
import js7.base.version.Version
import js7.data.agent.{AgentPath, AgentRunId}
import js7.data.command.CommonCommand
import js7.data.controller.ControllerId
import js7.data.event.EventId
import js7.data.item.SignableItem
import js7.data.order.{Order, OrderId}
import js7.data.other.HeartbeatTiming
import js7.data.subagent.SubagentState.*
import js7.data.value.expression.Expression
import scala.concurrent.duration.FiniteDuration

sealed trait SubagentCommand extends CommonCommand:
  type Response <: SubagentCommand.Response


object SubagentCommand extends CommonCommand.Companion:
  protected type Command = SubagentCommand
  sealed trait Response

  type Accepted = Accepted.type
  case object Accepted extends Response

  sealed trait Queueable extends SubagentCommand


  final case class Batch(commands: Seq[CorrelIdWrapped[SubagentCommand]])
  extends SubagentCommand, CommonBatch, Big:
    type Response = Batch.Response

  object Batch:
    final case class Response(responses: Seq[Checked[SubagentCommand.Response]])
    extends SubagentCommand.Response, Big:
      override def toString: String =
        val succeeded = responses count (_.isRight)
        s"Batch($succeeded succeeded and ${responses.size - succeeded} failed)"


  /** Registers the Controller identified by current User as a new Controller and couples it.
    * The Command is idempotent.
    */
  final case class DedicateSubagent(
    subagentId: SubagentId,
    agentPath: AgentPath,
    agentRunId: AgentRunId,
    controllerId: ControllerId)
  extends SubagentCommand:
    type Response = DedicateSubagent.Response

  object DedicateSubagent:
    final case class Response(
      subagentRunId: SubagentRunId,
      subagentEventId: EventId,
      version: Version)
    extends SubagentCommand.Response

    given Encoder.AsObject[DedicateSubagent] = deriveCodec[DedicateSubagent]
    given Decoder[DedicateSubagent] =
      c =>
        for
          subagentId <- c.get[SubagentId]("subagentId")
          agentPath <- c.get[AgentPath]("agentPath")
          agentRunId <- c.getOrElse[AgentRunId]("agentRunId")(AgentRunId.pastAgentVersion)
          controllerId <- c.get[ControllerId]("controllerId")
        yield
          DedicateSubagent(subagentId, agentPath, agentRunId, controllerId)


  /** @param detachProcessedOrdersUntilEventId Only for a Director knowing DetachProcessedOrders:
    *   Detach the processed Orders whose OrderProcessed event is not after `eventId`.
    *   The Director sets this when coupling the first time after its start, because it does not
    *   know the Orders which a previous run of the Director has not yet detached.
    */
  final case class CoupleDirector(
    subagentId: SubagentId,
    subagentRunId: SubagentRunId,
    eventId: EventId,
    heartbeatTiming: HeartbeatTiming,
    detachProcessedOrdersUntilEventId: Boolean = false)
  extends SubagentCommand:
    type Response = CoupleDirector.Response

  object CoupleDirector:
    final case class Response(version: Version)
    extends SubagentCommand.Response


  //final case class AttachItem(item: InventoryItem)
  //extends SubagentCommand {
  //  type Response = Accepted
  //
  //  override def toShortString = s"AttachItem(${item.key})"
  //}
  //object AttachItem

  // TODO Send and check AgentRunId with each command
  final case class AttachSignedItem(signed: Signed[SignableItem])
  extends SubagentCommand:
    type Response = Accepted

    override def toShortString = s"AttachSignedItem(${signed.value.key})"
  object AttachSignedItem:
    // Same serialization as SignedItemAdded event
    implicit val jsonEncoder: Encoder.AsObject[AttachSignedItem] =
      o => SignableItem.signedEncodeJson(o.signed.signedString, o.signed.value.itemRevision)

    implicit val jsonDecoder: Decoder[AttachSignedItem] =
      c => SignableItem.signedJsonDecoder.decodeJson(c.value).map(AttachSignedItem(_))

  sealed trait OrderCommand extends Queueable:
    def orderId: OrderId

  final case class StartOrderProcess(
    order: Order[Order.Processing],
    defaultArguments: Map[String, Expression],
    timeoutAt: Option[Timestamp] = None)
  extends OrderCommand:
    type Response = Accepted

    def orderId: OrderId = order.id
    override def toShortString = s"StartOrderProcess(${order.id})"

  final case class KillProcess(
    orderId: OrderId,
    signal: ProcessSignal = SIGTERM)
  extends OrderCommand:
    type Response = Accepted

  /** Detaches the processed Orders whose OrderProcessed event is not after `untilEventId`,
    * and terminates their StartOrderProcess idempotency detection.
    *
    * The Director sends this command after an OrderProcessed event via the command queue.
    * So it follows a maybe still repeated StartOrderProcess command, and precedes the next
    * StartOrderProcess command of the same Order.
    *
    * The command is idempotent: a repetition does not detach a later processed Order,
    * because its OrderProcessed event is after `untilEventId`.
    * (Since v2.9.2)
    */
  final case class DetachProcessedOrders(untilEventId: EventId)
  extends Queueable:
    type Response = Accepted

  object DetachProcessedOrders:
    /** Whether a Director or Subagent of `version` knows DetachProcessedOrders (since v2.9.2).
      *
      * 2.9.2-SNAPSHOT knows it, but a 2.9.1.1 hotfix does not.
      *
      * COMPATIBLE with v2.9.1: A Director or Subagent v2.9.1 detaches processed Orders with
      * ReleaseEvents.
      */
    def isKnownBy(version: Version): Boolean =
      version.isAtLeast("2.9.2")

  final case class ShutDown(
    processSignal: Option[ProcessSignal] = None,
    dropEventsAfter: Option[FiniteDuration] = None,
    dontWaitForDirector: Option[Boolean] = None, // COMPATIBLE with v2.9.0
    restart: Boolean = false)
  extends Queueable:
    type Response = Accepted

    override def toString = functionCallToString("Shutdown",
      processSignal,
      dropEventsAfter.map(o => s"dropEventsAfter=${o.pretty}"),
      restart ? "restart")

  object ShutDown:
    implicit val jsonCodec: Codec.AsObject[ShutDown] = deriveConfiguredCodec

  /** Some outer component no longer needs the events until (including) the given `untilEventId`.
    * JS7 may delete these events to reduce the journal,
    * keeping all events after `untilEventId`.
    * If the Director does not detach with DetachProcessedOrders (COMPATIBLE with v2.9.1),
    * the command MUST also be issued after OrderProcessed to release the OrderId.
    * This is to detect a duplicate (idempotent) StartOrderProcess command.
    */
  final case class ReleaseEvents(untilEventId: EventId)
  extends Queueable:
    type Response = Accepted

  case object NoOperation extends SubagentCommand:
    type Response = Accepted

  implicit val jsonCodec: TypedJsonCodec[SubagentCommand] = TypedJsonCodec[SubagentCommand](
    Subtype(deriveCodec[Batch]),
    Subtype[DedicateSubagent],
    Subtype(deriveConfiguredCodec[CoupleDirector]),
    //Subtype(deriveCodec[AttachItem]),
    Subtype[AttachSignedItem],
    Subtype(deriveCodec[StartOrderProcess]),
    Subtype(deriveCodec[DetachProcessedOrders]),
    Subtype(deriveCodec[ReleaseEvents]),
    Subtype[ShutDown],
    Subtype(deriveCodec[KillProcess]),
    Subtype(NoOperation))

  implicit val responseJsonCodec: TypedJsonCodec[Response] = TypedJsonCodec(
    Subtype(Accepted),
    Subtype.named(deriveCodec[DedicateSubagent.Response], "DedicateSubagent.Response"),
    Subtype.named(deriveCodec[CoupleDirector.Response], "CoupleDirector.Response"))
