package js7.common.pekkohttp.web

import cats.effect.{Deferred, IO, Resource, ResourceIO}
import cats.instances.vector.*
import cats.syntax.all.*
import com.typesafe.config.{Config, ConfigFactory}
import js7.base.catsutils.CatsEffectExtensions.defer
import js7.base.configutils.Configs.*
import js7.base.io.https.SSLContextProvider
import js7.base.log.Logger
import js7.base.log.Logger.syntax.*
import js7.base.monixutils.AsyncVariable
import js7.base.problem.Problems.WebServiceStillNotAvailableProblem
import js7.base.service.Service
import js7.base.utils.Allocated
import js7.base.utils.CatsUtils.syntax.RichResource
import js7.base.utils.ScalaUtils.syntax.*
import js7.base.web.Uri
import js7.common.configuration.{BasicConfiguration, CommonConfiguration}
import js7.common.https.SSLContextService
import js7.common.pekkohttp.StandardMarshallers.*
import js7.common.pekkohttp.web.PekkoWebServer.*
import js7.common.pekkohttp.web.auth.GateKeeper
import js7.common.pekkohttp.web.data.WebServerBinding
import js7.common.utils.FreeTcpPortFinder.findFreeTcpPort
import org.apache.pekko.actor.ActorSystem
import org.apache.pekko.http.scaladsl.server.Directives.complete
import org.apache.pekko.http.scaladsl.server.Route
import org.jetbrains.annotations.TestOnly
import scala.concurrent.duration.Deadline

/**
 * @author Joacim Zschimmer
 */
final class PekkoWebServer private(bindingAndResources: Vector[BindingAndResource])
extends WebServerBinding.HasLocalUris, Service.StoppableByRequest:

  private[web] val webServerBindings =
    bindingAndResources.map(_.webServerBinding)

  protected val webServerPorts =
    bindingAndResources.map(_.webServerBinding.toWebServerPort)

  private val portWebServersAllocated =
    AsyncVariable[Vector[Option[Allocated[IO, SinglePortPekkoWebServer]]]](Vector.empty)

  protected def startService =
    bindingAndResources
      .traverse(_.resource.toAllocated.map(Some(_)))
      .flatMap(portWebServersAllocated.set)
      .*>(runService:
        untilServiceStopRequested
          .guarantee(stopPortWebServers))


  def stopPortWebServers: IO[Unit] =
    logger.traceIO:
      portWebServersAllocated.value
        .map(_.flatMap(_.map(_.release)))
        .flatMap(_.parSequence)
        .map(_.combineAll)

  override def toString =
    s"PekkoWebServer(${webServerPorts mkString " "})"


object PekkoWebServer:
  private val logger = Logger[this.type]

  @TestOnly
  private val testConfig = config"""
    js7.web.server.auth.https-client-authentication = off
    js7.web.server.shutdown-timeout = 10s
    js7.web.server.shutdown-delay = 500ms
    """

  @TestOnly
  def testResource()(route: Route)(using ActorSystem): ResourceIO[PekkoWebServer] =
    testUriAndResource()(route)._2

  @TestOnly
  def testUriAndResource()(route: Route)(using ActorSystem)
  : (Uri, ResourceIO[PekkoWebServer]) =
    testUriAndResource(ConfigFactory.empty)(route)

  @TestOnly
  private def testUriAndResource(config: Config)(route: Route)(using ActorSystem)
  : (Uri, ResourceIO[PekkoWebServer]) =
    testUriAndResource(findFreeTcpPort(), config, route = route)

  @TestOnly
  private def testUriAndResource(
    port: Int = findFreeTcpPort(),
    config: Config = ConfigFactory.empty,
    route: Route)
    (using ActorSystem)
  : (Uri, ResourceIO[PekkoWebServer]) =
    Uri(s"http://127.0.0.1:$port") ->
      localHttp(port = port, config.withFallback(testConfig))(route)

  def localHttp(port: Int, config: Config)(route: Route)(using ActorSystem)
  : ResourceIO[PekkoWebServer] =
    service(Seq(WebServerBinding.localhostHttp(port)), SSLContextProvider.empty, config): _ =>
      BoundRoute.simple(route)

  def simple(conf: CommonConfiguration)(route: RouteBinding => Route)(using ActorSystem)
  : ResourceIO[PekkoWebServer] =
    service(conf.webServerBindings, conf.sslContextProvider, conf.config): routeBinding =>
      PekkoWebServer.BoundRoute.simple(conf):
        route(routeBinding)

  /** Runs a `SSLContextService`, too, if `webServerBindings` contains `Https`.
   */
  @TestOnly
  def withSSLContextService(webServerBindings: Seq[WebServerBinding], config: Config)
    (toBoundRoute: RouteBinding => BoundRoute)
    (using actorSystem: ActorSystem)
  : ResourceIO[PekkoWebServer] =
    val sslContextService =
      webServerBindings.collectFirst:
        case binding: WebServerBinding.Https =>
          SSLContextService.service(binding.httpsConfig, config)
      .getOrElse:
        SSLContextService.EmptyService
    sslContextService.flatMap: sslContextProvider =>
      service(webServerBindings, sslContextProvider, config)(toBoundRoute)

  def service(
    webServerBindings: Seq[WebServerBinding],
    sslContextProvider: SSLContextProvider,
    config: Config)
    (toBoundRoute: RouteBinding => BoundRoute)
    (using actorSystem: ActorSystem)
  : ResourceIO[PekkoWebServer] =
    Resource.defer:
      val shutdownTimeout = config.finiteDuration("js7.web.server.shutdown-timeout").orThrow
      val shutdownDelay = config.finiteDuration("js7.web.server.shutdown-delay").orThrow
      val httpsClientAuthRequired = config.getBoolean(
        "js7.web.server.auth.https-client-authentication")

      Service.resource:
        PekkoWebServer(
          webServerBindings.toVector.map: webServerBinding =>
            BindingAndResource(
              webServerBinding,
              SinglePortPekkoWebServer.resource(
                webServerBinding,
                toBoundRoute(_),
                sslContextProvider,
                shutdownTimeout = shutdownTimeout,
                shutdownDelay = shutdownDelay,
                httpsClientAuthRequired = httpsClientAuthRequired)))


  private final case class BindingAndResource(
    webServerBinding: WebServerBinding,
    resource: ResourceIO[SinglePortPekkoWebServer]):

    override def toString = webServerBinding.toString


  /** @param revision distinguishes a second RouteBinding from the first one, when the Route is
    *                 established anew due to changed HTTPS key or certificate. */
  final case class RouteBinding private[web](
    webServerBinding: WebServerBinding,
    revision: Int,
    whenStopRequested: Deferred[IO, Deadline])


  trait BoundRoute:
    def serviceName: String

    final val stillNotAvailableRoute: Route =
      complete(WebServiceStillNotAvailableProblem)

    def webServerRoute: IO[Route]

    def startupSecurityHint(binding: WebServerBinding): String

  object BoundRoute:
    def simple(conf: BasicConfiguration)(route: Route): BoundRoute =
      new ByConf(conf, route)

    private final class ByConf(conf: BasicConfiguration, route: Route) extends BoundRoute:
      val serviceName = conf.name
      val webServerRoute: IO[Route] = IO.pure(route)

      private val gateKeeperConf = GateKeeper.Configuration.fromConfig(conf.config)

      def startupSecurityHint(binding: WebServerBinding) =
        gateKeeperConf.secureStateString(binding)


    def simple(route: Route): BoundRoute =
      new Simple(route, serviceName = "")

    private final class Simple(route: Route, val serviceName: String) extends BoundRoute:
      val webServerRoute: IO[Route] = IO.pure(route)

      def startupSecurityHint(binding: WebServerBinding) = ""
