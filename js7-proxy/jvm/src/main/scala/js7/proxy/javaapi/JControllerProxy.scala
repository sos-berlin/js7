package js7.proxy.javaapi

import cats.effect.unsafe.IORuntime
import cats.effect.{IO, Resource, ResourceIO}
import io.vavr.control.Either as VEither
import java.util.Objects.requireNonNull
import java.util.List as JList
import java.util.concurrent.CompletableFuture
import javax.annotation.Nonnull
import js7.base.annotation.javaApi
import js7.base.auth.Admission
import js7.base.catsutils.Environment.environment
import js7.base.io.https.HttpsConfig
import js7.base.log.Logger.syntax.*
import js7.base.log.{LogLevel, Logger}
import js7.base.problem.Problem
import js7.base.utils.Allocated
import js7.base.utils.CatsUtils.Nel
import js7.base.utils.JavaUtils.Void
import js7.data.cluster.ClusterState
import js7.data.controller.ControllerCommand.AddOrdersResponse
import js7.data.event.{Event, EventId}
import js7.data.node.Js7ServerId
import js7.data.server.ServerSettingState
import js7.data_for_java.controller.JControllerState
import js7.data_for_java.order.JFreshOrder
import js7.data_for_java.reactor.ReactorConverters.*
import js7.data_for_java.server.JServerCertificate
import js7.data_for_java.vavr.VavrConverters.*
import js7.proxy.ControllerProxy
import js7.proxy.data.GroupAndProxyId
import js7.proxy.javaapi.JControllerProxy.*
import js7.proxy.javaapi.data.controller.JEventAndControllerState
import js7.proxy.javaapi.eventbus.JControllerEventBus
import js7.proxy.javaapi.log.JEngineLog
import reactor.core.publisher.Flux
import scala.reflect.ClassTag
import scala.jdk.CollectionConverters.*

/** Observes the Controller's event stream and provides the current JControllerState.
  * After use, stop with `stop()`.
  *
  * Java adapter for `JournaledProxy[JControllerState]`. */
@javaApi
final class JControllerProxy private[proxy](
  allocatedControllerProxy: Allocated[IO, ControllerProxy],
  val api: JControllerApi,
  val controllerEventBus: JControllerEventBus)
  (using ioRuntime: IORuntime):

  private def asScala: ControllerProxy =
    allocatedControllerProxy.allocatedThing

  private val prefetch = api.config.getInt("js7.web.server.prefetch")

  @Nonnull
  def untilCoupled: CompletableFuture[Void] =
    runIO:
      asScala.untilCoupled.as(Void)

  /** Listen to the already running event stream. */
  @Nonnull
  def flux(): Flux[JEventAndControllerState[Event]] =
    asScala.stream
      .map(JEventAndControllerState.apply)
      .asFlux

  @Nonnull
  def stop(): CompletableFuture[Void] =
    runIO:
      release.as(Void)

  def release: IO[Unit] =
    allocatedControllerProxy.release

  @Nonnull
  def currentState: JControllerState =
    JControllerState(asScala.currentState)

  @Nonnull
  def clusterState: ClusterState =
    asScala.currentState.clusterState

  /** A JEngineLog JResource.
    *
    * If Js7ServerId denotes a Subagent, then `engineLog` selects the active Controller
    * to reach the Subagent. In this case, one should use the returned engineLog only once,
    * to be sure to use the currently active Controller.
    *
    * Usage examples:
    * ```
    * // Use only once to go via the currently active Controller
    * var flux = jControllerProxy
    *   .engineLog(Js7ServerId.subagent(subagentId), LogLevel.info())
    *   .flatMap(engineLog ->
    *     engineLog.byteLogLineFlux(...))
    * ```
    *
    * Resuable only for primaryController and backupController
    * ```
    * // Reusable, because independent of currently active Controller
    * // But it isn't faster
    * var primaryControllerInfoLog = jControllerProxy
    *   .engineLog(Js7ServerId.primaryController, LogLevel.info());
    * var flux = primaryControllerEngineLog.byteLogLineFlux(...))
    * ```
    *
    * @return A Flux with a single JEngineLog
    */
  def engineLog(serverId: Js7ServerId, logLevel: LogLevel): Flux[JEngineLog] =
    JResource:
      JEngineLog.resource(this, serverId, logLevel)
    .asFlux

  /** Like JControllerApi addOrders, but waits until the Proxy mirrors the added orders. */
  @Nonnull
  def addOrders(@Nonnull orders: Flux[JFreshOrder])
  : CompletableFuture[VEither[Problem, AddOrdersResponse]] =
    runIO:
      asScala.addOrders:
        orders.asFs2Stream(bufferSize = prefetch).map(_.asScala)
      .map(_.toVavr)

  /** The public TLS certificates of the Controller nodes and Subagents, with their roles.
    *
    * A certificate has the role
    * - `Server` if the server presents it to clients,
    * - `Client` if the server presents it to other servers, and
    * - `Trusted` if it is in one of the server's trust stores.
    *
    * One certificate may have several roles, then it is returned once for each role
    * (for example, as server and client certificate, if the server has no separate client
    * key store). The certificates of a key store include the certificate chain.
    *
    * The list is sorted by server (Controller nodes first), role and subject.
    * A server without certificates (for example, if it uses only HTTP) is not represented.
    * A passive Controller's certificates are present only when the passive Controller had been
    * active once. */
  @Nonnull
  def httpsCertificates: JList[JServerCertificate] =
    asScala.currentState.keyTo(ServerSettingState).values.toVector
      .sortBy(_.path.string)
      .flatMap: serverSettingState =>
        serverSettingState.certificates.toVector.sorted.map: certificateWithRole =>
          JServerCertificate(
            certificateWithRole.certificate.x509Certificate,
            certificateWithRole.role,
            serverSettingState.path.serverId)
      .asJava

  /**
    * Synchronize this mirror with an EventId.
    * The Future completes when this mirror has reached the requested EventId.
    */
  @Nonnull
  def sync(eventId: EventId): CompletableFuture[Void] =
    runIO:
      asScala.sync(eventId)
        .map(_ => Void)

  @Nonnull
  def when(@Nonnull predicate: JEventAndControllerState[Event] => Boolean)
  : CompletableFuture[JEventAndControllerState[Event]] =
    runIO:
      requireNonNull(predicate)
      asScala.when(es => predicate(JEventAndControllerState(es)))
        .map(JEventAndControllerState.apply)

  private def runIO[A](io: IO[A])(using name: sourcecode.Name): CompletableFuture[A] =
    logger.traceIO(name.value):
      io
    .unsafeToCompletableFuture()


object JControllerProxy:
  private val logger = Logger[this.type]

  /** For Scala usage. */
  def resource(
    allocatedControllerProxy: Allocated[IO, ControllerProxy],
    api: JControllerApi,
    controllerEventBus: JControllerEventBus = new JControllerEventBus)
  : ResourceIO[JControllerProxy] =
    Resource.make(
      acquire =
        environment[IORuntime].map: ioRuntime =>
          new JControllerProxy(allocatedControllerProxy, api, controllerEventBus)(using ioRuntime))(
      release = _.release)

  /** Complete Resource with [[JProxyContext]] and [[JControllerApi]] — for Scala usage. */
  def completeResource(
    admissions: Nel[Admission],
    httpsConfig: HttpsConfig = HttpsConfig.empty,
    groupAndProxyId: Option[GroupAndProxyId] = None)
  : ResourceIO[JControllerProxy] =
    for
      jContext <- JProxyContext.resource(groupAndProxyId, httpsConfig)
      jControllerApi <- jContext.controllerApiResource(admissions)
      jProxy <- jControllerApi.proxyResource()
    yield
      jProxy
