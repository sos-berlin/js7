package js7.common.pekkohttp.web

import cats.effect.IO
import cats.effect.unsafe.IORuntime
import java.net.InetSocketAddress
import java.nio.file.Files.{createDirectory, createTempDirectory}
import js7.base.config.Js7Config
import js7.base.configutils.Configs.*
import js7.base.generic.SecretString
import js7.base.io.JavaResource
import js7.base.io.file.FileUtils.deleteDirectoryRecursively
import js7.base.io.file.FileUtils.syntax.*
import js7.base.io.https.Https.loadSSLContext
import js7.base.io.https.{HttpsConfig, KeyStoreRef, SSLContextProvider}
import js7.base.problem.Checked.Ops
import js7.base.test.OurTestSuite
import js7.base.thread.CatsBlocking.syntax.*
import js7.base.thread.Futures.implicits.*
import js7.base.time.ScalaTime.*
import js7.common.http.PekkoHttpUtils.*
import js7.common.pekkohttp.web.PekkoWebServerClientKeyStoreTest.*
import js7.common.pekkohttp.web.data.WebServerBinding
import js7.common.pekkoutils.Pekkos
import js7.common.pekkoutils.Pekkos.newActorSystem
import js7.common.utils.FreeTcpPortFinder.findFreeTcpPort
import org.apache.pekko.actor.ActorSystem
import org.apache.pekko.http.scaladsl.model.HttpMethods.GET
import org.apache.pekko.http.scaladsl.model.HttpRequest
import org.apache.pekko.http.scaladsl.model.StatusCodes.OK
import org.apache.pekko.http.scaladsl.server.Directives.*
import org.apache.pekko.http.scaladsl.{ConnectionContext, Http}
import js7.base.utils.ScalaUtils.syntax.RichThrowable
import scala.util.Try

/** The HTTPS web server uses its own key store,
  * even if the SSLContextProvider (for HTTPS clients) uses another key store,
  * as with `js7.web.https.client-keystore`. */
final class PekkoWebServerClientKeyStoreTest extends OurTestSuite:

  private given IORuntime = ioRuntime

  "The web server presents the certificate of its server key store, not the client's" in:
    withWebServer(
      // Like js7.web.https.client-keystore: another key store with another certificate
      toHttpsConfig = serverKeyStoreRef => HttpsConfig(
        keyStoreRef = Some(serverKeyStoreRef),
        clientKeyStoreRef = Some(clientKeyStoreRef))
    ): (httpsPort, actorSystem) =>
      given ActorSystem = actorSystem
      IO.blocking:
        // The client trusts only the certificate of the server key store
        val connectionContext = ConnectionContext.httpsClient(
          loadSSLContext(HttpsConfig(trustStoreRefs = Seq(PekkoWebServerTest.ClientTrustStoreRef))))
        val response = Http()
          .singleRequest(
            HttpRequest(GET, s"https://localhost:$httpsPort/TEST"),
            connectionContext)
          .await(99.s)
        assert(response.status == OK)
        assert(response.utf8String.await(99.s) == "OKAY")

  "The web server does not start if the SSLContextProvider has not the binding's key store" in:
    // Otherwise it would present the certificate of another key store
    val tried = Try:
      withWebServer(
        toHttpsConfig = _ => HttpsConfig(clientKeyStoreRef = Some(clientKeyStoreRef))
      ): (_, _) =>
        IO.unit
    val t = tried.failed.get
    assert(t.toStringWithCauses.contains("has not the server key store"), t.toStringWithCauses)

  private def withWebServer(toHttpsConfig: KeyStoreRef => HttpsConfig)
    (body: (Int, ActorSystem) => IO[Unit])
  : Unit =
    given actorSystem: ActorSystem =
      newActorSystem("PekkoWebServerClientKeyStoreTest", executionContext = ioRuntime.compute)
    val directory = createTempDirectory("PekkoWebServerClientKeyStoreTest-")
    try
      val httpsPort = findFreeTcpPort()
      val serverKeyStoreFile = directory / "private" / "https-keystore.p12"
      createDirectory(directory / "private")
      PekkoWebServerTest.KeyStoreResource.copyToFile(serverKeyStoreFile)
      val serverKeyStoreRef = KeyStoreRef.fromSubconfig(
        config"""
          key-password = "jobscheduler"
          store-password = "jobscheduler"
          """,
        serverKeyStoreFile
      ).orThrow

      val sslContextProvider = SSLContextProvider.static(toHttpsConfig(serverKeyStoreRef))

      val config = config"""
        js7.web.server.auth.https-client-authentication = off
        js7.web.server.shutdown-timeout = 10s
        js7.web.server.shutdown-delay = 0s
        """.withFallback(Js7Config.defaultConfig)

      PekkoWebServer
        .service(
          Seq(WebServerBinding.Https(
            new InetSocketAddress("127.0.0.1", httpsPort), serverKeyStoreRef)),
          sslContextProvider,
          config
        ): _ =>
          PekkoWebServer.BoundRoute.simple:
            path("TEST"):
              complete("OKAY")
        .surround:
          body(httpsPort, actorSystem)
        .await(99.s)
    finally
      Pekkos.terminateAndWait(summon[ActorSystem], 10.s)
      deleteDirectoryRecursively(directory)


object PekkoWebServerClientKeyStoreTest:
  /** Another key store, with a certificate the client does not trust. */
  private val OtherKeyStoreResource = JavaResource(getClass.getClassLoader,
    "js7/common/pekkohttp/https/test2-resources/private/https-keystore.p12")

  private val clientKeyStoreRef = KeyStoreRef(
    OtherKeyStoreResource.url,
    alias = None,
    storePassword = SecretString("jobscheduler"),
    keyPassword = SecretString("jobscheduler"))
