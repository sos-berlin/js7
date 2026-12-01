package js7.controller.client

import cats.effect.{IO, ResourceIO}
import com.typesafe.config.{Config, ConfigFactory}
import js7.base.auth.{Admission, UserAndPassword}
import js7.base.io.https.SSLContextProvider
import js7.base.session.SessionApi
import js7.base.utils.CatsUtils.Nel
import js7.base.web.Uri
import js7.common.http.PekkoHttpClient
import js7.common.pekkoutils.Pekkos.actorSystemResource
import org.apache.pekko.actor.ActorSystem
import org.jetbrains.annotations.TestOnly
import scala.concurrent.duration.FiniteDuration

class PekkoHttpControllerApi(
  val baseUri: Uri,
  protected final val userAndPassword: Option[UserAndPassword],
  actorSystem: ActorSystem,
  protected final val config: Config = ConfigFactory.empty,
  sslContextProvider: SSLContextProvider = SSLContextProvider.empty,
  override protected final val loginDelays: () => Iterator[FiniteDuration] =
  SessionApi.defaultLoginDelays,
  name: String = "")
extends HttpControllerApi, SessionApi.HasUserAndPassword, AutoCloseable:

  final val httpClient: PekkoHttpClient =
    new PekkoHttpClient.Standard(
      baseUri, HttpControllerApi.UriPrefixPath, actorSystem, sslContextProvider, name = name)

  def close(): Unit =
    logOpenSession()
    httpClient.close()


object PekkoHttpControllerApi:
  private val defaultName = "ControllerApi"

  /** Logs out when the resource is being released. */
  @TestOnly
  def separatePekkoResource(
    admission: Admission,
    sslContextProvider: SSLContextProvider = SSLContextProvider.empty,
    config: Config = ConfigFactory.empty,
    name: String = "")
  : ResourceIO[HttpControllerApi] =
    val myName = if name.nonEmpty then name else "PekkoHttpControllerApi"
    for
      actorSystem <- actorSystemResource(name = myName, config)
      api <- resource(admission, sslContextProvider, name = myName)(using actorSystem)
    yield api

  def admissionsToApiResource(
    admissions: Nel[Admission],
    sslContextProvider: SSLContextProvider = SSLContextProvider.empty,
    name: String = defaultName)
    (implicit actorSystem: ActorSystem)
  : ResourceIO[Nel[HttpControllerApi]] =
    admissions.zipWithIndex.traverse: (a, i) =>
      resource(a, sslContextProvider, name = s"$name-$i")

  /** Logs out when the resource is being released. */
  def resource(
    admission: Admission,
    sslContextProvider: SSLContextProvider = SSLContextProvider.empty,
    loginDelays: () => Iterator[FiniteDuration] = SessionApi.defaultLoginDelays,
    name: String = defaultName)
    (implicit actorSystem: ActorSystem)
  : ResourceIO[HttpControllerApi] =
    for
      httpClient <- PekkoHttpClient.resource(
        admission.uri, uriPrefixPath = HttpControllerApi.UriPrefixPath,
        sslContextProvider, name = name)
      api <- HttpControllerApi.resource(admission, httpClient, loginDelays)
    yield api
