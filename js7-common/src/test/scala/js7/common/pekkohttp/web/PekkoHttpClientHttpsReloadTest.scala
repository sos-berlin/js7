package js7.common.pekkohttp.web

import cats.effect.IO
import cats.effect.unsafe.IORuntime
import java.net.InetSocketAddress
import java.nio.file.Files.createTempDirectory
import java.nio.file.StandardCopyOption.REPLACE_EXISTING
import js7.base.auth.SessionToken
import js7.base.config.Js7Config
import js7.base.configutils.Configs.*
import js7.base.generic.SecretString
import js7.base.io.JavaResource
import js7.base.io.file.FileUtils.deleteDirectoryRecursively
import js7.base.io.file.FileUtils.syntax.*
import js7.base.io.file.watch.DirectoryWatchSettings
import js7.base.io.https.{HttpsConfig, KeyStoreRef, TrustStoreRef}
import js7.base.problem.Checked.Ops
import js7.base.test.OurTestSuite
import js7.base.thread.CatsBlocking.syntax.*
import js7.base.time.ScalaTime.*
import js7.base.utils.Allocated
import js7.base.utils.CatsUtils.syntax.RichResource
import js7.base.web.Uri
import js7.common.http.PekkoHttpClient
import js7.common.https.SSLContextService
import js7.common.pekkohttp.web.data.WebServerBinding
import js7.common.pekkoutils.Pekkos
import js7.common.pekkoutils.Pekkos.newActorSystem
import js7.common.utils.FreeTcpPortFinder.findFreeTcpPort
import org.apache.pekko.actor.ActorSystem
import org.apache.pekko.http.scaladsl.server.Directives.*
import org.scalatest.BeforeAndAfterAll
import scala.concurrent.duration.Deadline.now
import scala.util.Try

/** A PekkoHttpClient with an SSLContextService uses the changed trust store without restart. */
final class PekkoHttpClientHttpsReloadTest extends OurTestSuite, BeforeAndAfterAll:

  private given IORuntime = ioRuntime
  private given ActorSystem =
    newActorSystem("PekkoHttpClientHttpsReloadTest", executionContext = ioRuntime.compute)

  private lazy val httpsPort = findFreeTcpPort()
  private lazy val directory = createTempDirectory("PekkoHttpClientHttpsReloadTest-")
  private lazy val trustStoreFile = directory / "https-truststore.p12"
  private lazy val keyStoreFile = directory / "https-keystore.p12"

  private given IO[Option[SessionToken]] = IO.none

  private lazy val webServer: Allocated[IO, PekkoWebServer] =
    PekkoWebServerTest.KeyStoreResource.copyToFile(keyStoreFile)
    val keyStoreRef = KeyStoreRef.fromSubconfig(
      config"""
        key-password = "jobscheduler"
        store-password = "jobscheduler"
        """,
      keyStoreFile).orThrow
    PekkoWebServer.withSSLContextService(
        Seq(WebServerBinding.Https(InetSocketAddress("127.0.0.1", httpsPort), keyStoreRef)),
        config"""
          js7.web.server.auth.https-client-authentication = off
          js7.web.server.shutdown-timeout = 10s
          js7.web.server.shutdown-delay = 500ms
          """.withFallback(Js7Config.defaultConfig)): _ =>
        PekkoWebServer.BoundRoute.simple:
          path("TEST"):
            complete("OKAY")
    .toAllocated
    .await(99.s)

  private lazy val httpsConfig = HttpsConfig(
    trustStoreRefs = Seq(TrustStoreRef(trustStoreFile, SecretString("jobscheduler"))))

  private lazy val contextService: Allocated[IO, SSLContextService] =
    PekkoWebServerTest.TrustStoreResource.copyToFile(trustStoreFile)
    SSLContextService
      .service(httpsConfig, DirectoryWatchSettings.forTest())
      .toAllocated
      .await(99.s)

  private lazy val client = new PekkoHttpClient.Standard(
    Uri(s"https://localhost:$httpsPort"),
    uriPrefixPath = "",
    summon[ActorSystem],
    contextService.allocatedThing)

  private def get: Try[String] =
    Try:
      client.get_[String](Uri(s"https://localhost:$httpsPort/TEST")).await(99.s)

  private def eventually(what: String)(condition: Try[String] => Boolean): Unit =
    val until = now + 99.s
    var tried = get
    while now < until && !condition(tried) do
      sleep(200.ms)
      tried = get
    assert(condition(tried), what)

  override def beforeAll() =
    super.beforeAll()
    webServer
    contextService

  override def afterAll() =
    try
      client.close()
      contextService.release.await(99.s)
      webServer.release.await(99.s)
      Pekkos.terminateAndWait(summon[ActorSystem], 10.s)
      deleteDirectoryRecursively(directory)
    finally
      super.afterAll()

  "Trusted server certificate" in:
    assert(get.get == "OKAY")

  "Replaced trust store does not trust the server certificate" in:
    PekkoHttpClientHttpsReloadTest.ChangedTrustStoreResource.copyToFile(
      trustStoreFile, REPLACE_EXISTING)
    eventually("untrusted")(_.isFailure)

  "Restored trust store trusts the server certificate again" in:
    PekkoWebServerTest.TrustStoreResource.copyToFile(
      trustStoreFile, REPLACE_EXISTING)
    eventually("trusted again")(_.toOption.contains("OKAY"))


object PekkoHttpClientHttpsReloadTest:
  private val ChangedTrustStoreResource = JavaResource(getClass.getClassLoader,
    "js7/common/pekkohttp/https/test2-resources/export/https-truststore.p12")
