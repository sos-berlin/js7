package js7.proxy

import cats.effect.kernel.Resource
import cats.effect.{IO, ResourceIO}
import cats.syntax.foldable.*
import com.typesafe.config.Config
import fs2.Stream
import io.circe.{Decoder, Json, JsonObject}
import izumi.reflect.Tag
import js7.base.catsutils.CatsEffectExtensions.left
import js7.base.catsutils.CatsExtensions.{tryIt, untry}
import js7.base.circeutils.CirceUtils.RichJson
import js7.base.crypt.Signed
import js7.base.eventbus.StandardEventBus
import js7.base.fs2utils.StreamExtensions.+:
import js7.base.generic.Completed
import js7.base.log.Logger.syntax.*
import js7.base.log.{CorrelId, Logger}
import js7.base.monixlike.MonixLikeExtensions.onErrorRestartLoop
import js7.base.monixutils.{AsyncVariable, RefCountedResource}
import js7.base.problem.{Checked, Problem}
import js7.base.session.SessionApi
import js7.base.time.ScalaTime.*
import js7.base.utils.Allocated
import js7.base.utils.CatsUtils.Nel
import js7.base.utils.CatsUtils.syntax.*
import js7.base.utils.ScalaUtils.syntax.*
import js7.base.web.HttpClient.{HttpException, isTemporaryUnreachable, liftProblem}
import js7.base.web.{HttpClient, Uri}
import js7.cluster.watch.ClusterWatchService
import js7.cluster.watch.api.ActiveClusterNodeSelector
import js7.controller.client.HttpControllerApi
import js7.data.cluster.ClusterWatchProblems.ClusterNodeLostEventNotConfirmedProblem
import js7.data.cluster.{ClusterState, ClusterWatchId, Confirmer}
import js7.data.controller.ControllerCommand.Response.Accepted
import js7.data.controller.ControllerCommand.{AddOrder, AddOrders, ClusterAppointNodes, ReleaseEvents}
import js7.data.controller.ControllerState.*
import js7.data.controller.{ControllerCommand, ControllerState}
import js7.data.event.{Event, EventId, EventRequest, JournalInfo, KeyedEvent, Stamped}
import js7.data.item.ItemOperation.{AddOrChangeSigned, AddVersion, RemoveVersioned}
import js7.data.item.{ItemOperation, SignableItem, UnsignedSimpleItem, VersionId, VersionedItemPath}
import js7.data.node.NodeId
import js7.data.order.{FreshOrder, OrderId}
import js7.proxy.ControllerApi.*
import js7.proxy.JournaledProxy.EndOfEventStreamException
import js7.proxy.configuration.ProxyConf
import js7.proxy.data.event.{EventAndState, ProxyEvent}
import org.apache.pekko.util.ByteString
import org.jetbrains.annotations.TestOnly
import scala.collection.immutable
import scala.concurrent.duration.Deadline.now
import scala.util.Failure

final class ControllerApi(
  val apisResource: ResourceIO[Nel[HttpControllerApi]],
  proxyConf: ProxyConf = ProxyConf.default,
  register: Option[ControllerApiRegister] = None,
  failWhenUnreachable: Boolean = false,
  dontLogoutAtStop: Boolean = false)
extends ControllerApiWithHttp:

  private val primaryControllerApiCache: RefCountedResource[HttpControllerApi] =
    RefCountedResource:
      apisResource.map: apis =>
        apis.head

  private val backupControllerApiCache: RefCountedResource[HttpControllerApi] =
    RefCountedResource:
      apisResource.map: apis =>
        apis.get(1).getOrElse(throw IllegalStateException("No backup Controller configured"))

  private val activeControllerApiCache: RefCountedResource[HttpControllerApi] =
    RefCountedResource:
      ActiveClusterNodeSelector.selectActiveNodeApi[HttpControllerApi](
        apisResource,
        proxyConf.recouplingStreamReaderConf.delayConf)

  private val clusterWatchService = AsyncVariable[Option[Allocated[IO, ClusterWatchService]]](None)
  private var _engineMetricsAllowed = false

  register.foreach(_.add(this))

  // ControllerApi is used in a ScalaConcurrentHashMap
  override def equals(o: Any) = this eq o.asInstanceOf[AnyRef]
  override def hashCode() = System.identityHashCode(this)

  def primaryHttpControllerApiResource(using sourcecode.Enclosing) =
    primaryControllerApiCache.resource

  def backupHttpControllerApiResource(using sourcecode.Enclosing) =
    backupControllerApiCache.resource

  def activeHttpControllerApiResource(using sourcecode.Enclosing) =
    activeControllerApiCache.resource

  def stop: IO[Unit] =
    IO.defer:
      stopClusterWatch.guarantee:
        logger.debugIO:
          IO.defer:
            allowEngineMetrics(false)
            register.foreach(_.remove(this))
            IO.whenA(dontLogoutAtStop):
              activeControllerApiCache.cachedValue
                .fold(IO.unit): api =>
                  IO(api.clearSession())
            .productR:
              activeControllerApiCache.release

  /** For testing (it's slow): wait for a condition in the running event stream. **/
  def when(predicate: EventAndState[Event, ControllerState] => Boolean)
  : IO[EventAndState[Event, ControllerState]] =
    CorrelId.bindIfEmpty:
      JournaledProxy.stream(apisResource, None, _ => (), proxyConf)
        .filter(predicate)
        .head.compile.last
        .map(_.getOrElse(throw new EndOfEventStreamException))

  @TestOnly
  def eventStream[E <: Event: Tag](eventRequest: EventRequest[E])(using Decoder[KeyedEvent[E]])
  : Stream[IO, Stamped[KeyedEvent[E]]] =
    logger.debugStream:
      Stream.force:
        activeHttpControllerApiResource.use: api =>
          api.loginAndRetryIfSessionLost:
            IO:
              api.eventStream(eventRequest, heartbeat = Some(1.s/*TODO*/))
        .flatten

  /** Read events and state from Controller. */
  def eventAndStateStream(
    proxyEventBus: StandardEventBus[ProxyEvent] = new StandardEventBus,
    fromEventId: Option[EventId] = None,
    beanName: String = "")
  : Stream[IO, EventAndState[Event, ControllerState]] =
    // CorrelId.bind ???
    logger.debugStream:
      JournaledProxy.stream(apisResource, fromEventId, proxyEventBus.publish, proxyConf,
        beanName = beanName)

  def controllerProxy(
    proxyEventBus: StandardEventBus[ProxyEvent] = new StandardEventBus,
    eventBus: JournaledStateEventBus[ControllerState] = new JournaledStateEventBus[ControllerState])
  : ResourceIO[ControllerProxy] =
    /*CorrelId.bindIfEmpty???*/(logger.debugResource:
      ControllerProxy.service(this, apisResource, proxyEventBus, eventBus, proxyConf))

  def clusterAppointNodes(idToUri: Map[NodeId, Uri], activeId: NodeId)
  : IO[Checked[Accepted]] =
    executeCommand(ClusterAppointNodes(idToUri, activeId))

  def updateRepo(
    versionId: VersionId,
    signedItems: immutable.Iterable[Signed[SignableItem]] = Nil,
    delete: immutable.Iterable[VersionedItemPath] = Nil)
  : IO[Checked[Completed]] =
    updateItems:
      AddVersion(versionId) +:
        Stream.iterable(signedItems).map(o => AddOrChangeSigned(o.signedString)).append:
          Stream.iterable(delete).map(RemoveVersioned.apply)

  def updateUnsignedSimpleItems(items: Iterable[UnsignedSimpleItem]): IO[Checked[Completed]] =
    updateItems:
      Stream.iterable(items) map ItemOperation.AddOrChangeSimple.apply

  def updateSignedItems(items: Iterable[Signed[SignableItem]], versionId: Option[VersionId] = None)
  : IO[Checked[Completed]] =
    updateItems:
      Stream.iterable(versionId).map(AddVersion(_)) ++
        Stream.iterable(items).map(o => ItemOperation.AddOrChangeSigned(o.signedString))

  def updateItems(operations: Stream[IO, ItemOperation]): IO[Checked[Completed]] =
    logger.debugIO:
      untilReachable:
        _.postStream[ItemOperation, JsonObject](
          "controller/api/item",
          operations)
      .map(_.map((_: JsonObject) => Completed))

  def addOrders(orders: IterableOnce[FreshOrder]): IO[Checked[AddOrders.Response]] =
    addOrders:
      Stream.fromIterator[IO](orders.iterator, chunkSize = 1)

  def addOrders(orders: Stream[IO, FreshOrder]): IO[Checked[AddOrders.Response]] =
    logger.debugIO:
      untilReachable:
        _.postStream[FreshOrder, Json]("controller/api/order", orders)
      .map(_.flatMap(_.checkedAs[AddOrders.Response]))

  /** @return true if added, otherwise false because of duplicate OrderId. */
  def addOrder(order: FreshOrder): IO[Checked[Boolean]] =
    executeCommand(AddOrder(order))
      .map(_.map(o => !o.ignoredBecauseDuplicate))

  def deleteOrdersWhenTerminated(orderIds: Stream[IO, OrderId])
  : IO[Checked[ControllerCommand.Response.Accepted]] =
    logger.debugIO:
      untilReachable:
        _.postStream[OrderId, Json](
          "controller/api/order/DeleteOrdersWhenTerminated",
          orderIds)
      .map(_.flatMap(_
        .checkedAs[ControllerCommand.Response]
        .map(_.asInstanceOf[ControllerCommand.Response.Accepted])))

  def releaseEvents(eventId: EventId): IO[Checked[Completed]] =
    executeCommand(ReleaseEvents(eventId))
      .map(_.map((_: ControllerCommand.Response.Accepted) => Completed))

  def executeCommand[C <: ControllerCommand](command: C): IO[Checked[command.Response]] =
    logger.debugIO(s"executeCommand ${command.toShortString}"):
      untilReachable(_.executeCommand(command))

  def clusterWatchResource(
    clusterWatchId: ClusterWatchId,
    onNodeLossEventConfirmRequired: ClusterNodeLostEventNotConfirmedProblem => Unit = _ => (),
    requireFailoverConfirmation: Boolean,
    config: Config)
  : ResourceIO[ClusterWatchService] =
    Resource.make(
      acquire = startClusterWatch(
        clusterWatchId,
        onNodeLossEventConfirmRequired,
        requireFailoverConfirmation = requireFailoverConfirmation,
        config))(
      release = _ => stopClusterWatch)

  def startClusterWatch(
    clusterWatchId: ClusterWatchId,
    onNodeLossEventConfirmRequired: ClusterNodeLostEventNotConfirmedProblem => Unit = _ => (),
    requireFailoverConfirmation: Boolean,
    config: Config)
  : IO[ClusterWatchService] =
    clusterWatchService
      .update:
        case Some(service) => IO.some(service)
        case None =>
          ClusterWatchService
            .service(clusterWatchId, apisResource, config,
              onNodeLossEventConfirmRequired =
                _.foldMapM: problem =>
                  IO(onNodeLossEventConfirmRequired(problem)),
              requireFailoverConfirmation = requireFailoverConfirmation)
            .toAllocated
            .map(Some(_))
      .map(_.get.allocatedThing)

  def stopClusterWatch: IO[Unit] =
    clusterWatchService
      .update(_.fold(IO.none)(_.release.as(None)))
      .void

  def manuallyConfirmNodeLoss(lostNodeId: NodeId, confirmer: Confirmer): IO[Checked[Unit]] =
    clusterWatchService.value
      .flatMap:
        case None =>
          IO.left(Problem("No ClusterWatchService"))
        case Some(allo) =>
          allo.allocatedThing.manuallyConfirmNodeLoss(lostNodeId, confirmer)

  /** When active, the Engine's Prometheus metrics will be queried.
    *
    * Don't set a second instance of ControllerApi (Proxy) as active.
    * Otherwise, Prometheus would collect Engine metrics twice,
    * doubling measurements, CPU and Disk usage.
    */
  def allowEngineMetrics(allowed: Boolean): Unit =
    logger.debug(s"allowEngineMetrics $allowed")
    _engineMetricsAllowed = allowed

  def metrics(deep: Boolean): IO[Checked[fs2.Stream[IO, ByteString]]] =
    useApi: api =>
      locally:
        if _engineMetricsAllowed then
          api.metrics(deep = deep)
        else
          IO.pure(fs2.Stream.emit(ByteString(s"# ControllerApi is not active.\n")))

  //def executeAgentCommand(agentPath: AgentPath, command: AgentCommand)
  //: IO[Checked[command.Response]] =
  //  logger.debugIO("executeAgentCommand", command.toShortString)(
  //    untilReachable(_.executeAgentCommand(agentPath, command)))

  def journalInfo: IO[Checked[JournalInfo]] =
    logger.debugIO:
      untilReachable(_.journalInfo)

  def controllerState: IO[Checked[ControllerState]] =
    logger.debugIO:
      untilReachable(_.snapshot())

  /** Fetch the WHOLE ControllerState only to select the ClusterState. */
  @TestOnly
  def clusterState: IO[Checked[ClusterState]] =
    controllerState.map(_.map(_.clusterState))

  private def untilReachable[A](body: HttpControllerApi => IO[A]): IO[Checked[A]] =
    CorrelId.bindIfEmpty:
      if !failWhenUnreachable then
        untilReachable1(body)
      else
        useApi(body)

  private def useApi[A](body: HttpControllerApi => IO[A]): IO[Checked[A]] =
    liftProblem:
      activeHttpControllerApiResource.use: api =>
        api.loginAndRetryIfSessionLost:
          body(api)

  private def untilReachable1[A](body: HttpControllerApi => IO[A]): IO[Checked[A]] =
    IO.defer:
      // TODO Similar to SessionApi.retryUntilReachable
      val delays = SessionApi.defaultLoginDelays()
      var warned = now - 1.h
      activeHttpControllerApiResource.use: api =>
        api.loginAndRetryIfSessionLost:
          body(api)
        .tryIt.map:
          case Failure(t: HttpException) if t.statusInt == 503/*Service unavailable*/ =>
            Failure(t) // Trigger onErrorRestartLoop
          case o => HttpClient.failureToChecked(o)
        .untry
      .onErrorRestartLoop(()):
        case (t, _, retry) if isTemporaryUnreachable(t) && delays.hasNext =>
          if warned.elapsed >= 60.s then
            logger.warn(s"⟲ Will retry after error: ${t.toStringWithCauses}")
            warned = now
          else
            logger.debug(t.toStringWithCauses)
          activeControllerApiCache.clear *>
            IO.sleep(delays.next()) *>
            retry(())

        case (t, _, _) => IO.raiseError(t)


object ControllerApi:
  private val logger = Logger[this.type]

  def resource(
    apisResource: ResourceIO[Nel[HttpControllerApi]],
    register: Option[ControllerApiRegister] = None,
    proxyConf: ProxyConf = ProxyConf.default,
    dontLogoutAtStop: Boolean = false)
  : ResourceIO[ControllerApi] =
    // Don't use any other Resource here, because public ControllerApi#stop is called directly,
    // which can't release outer Resources.
    Resource.make(
      acquire = IO:
        ControllerApi(apisResource, proxyConf, register, dontLogoutAtStop = dontLogoutAtStop))(
      release = _.stop)
