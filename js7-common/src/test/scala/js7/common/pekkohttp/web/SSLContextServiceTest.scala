package js7.common.pekkohttp.web

import cats.effect.{Deferred, IO, Ref}
import java.nio.file.StandardCopyOption.REPLACE_EXISTING
import js7.base.generic.SecretString
import js7.base.io.JavaResource
import js7.base.io.file.FileUtils.syntax.*
import js7.base.io.file.FileUtils.temporaryDirectoryResource
import js7.base.io.file.watch.DirectoryWatchSettings
import js7.base.crypt.x509.X509Cert
import js7.base.io.https.CertificateRole.{Client, Server, Trusted}
import js7.base.io.https.{CertificateWithRole, HttpsConfig, KeyStoreRef, SSLContextProvider, TrustStoreRef}
import js7.base.problem.Checked.Ops
import js7.base.test.OurAsyncTestSuite
import js7.base.time.ScalaTime.*
import js7.base.time.TimestampForTests.ts
import js7.common.https.SSLContextService
import js7.data.event.KeyedEvent.NoKey
import js7.data.event.{EventColl, KeyedEvent}
import js7.data.server.ServerSettingEvent.{CertificateAdded, CertificateEvent, CertificateRemoved}
import js7.data.server.ServerTestData.{otherCert, otherCertPem, testCert, testCertPem}
import js7.data.subagent.SubagentEvent.{SubagentCertificateAdded, SubagentCertificateRemoved}
import js7.data.subagent.{SubagentEvent, SubagentState}
import js7.tester.ScalaTestUtils
import scala.concurrent.duration.Deadline.now

final class SSLContextServiceTest extends OurAsyncTestSuite:

  private val settings = DirectoryWatchSettings.forTest()

  "No stores: sslContext is None, the service runs" in:
    SSLContextService.service(HttpsConfig.empty, settings).use: service =>
      cats.effect.IO(assert(service.sslContext.isEmpty))

  "Unreadable store" - {
    "Unreadable at start: the service does not start" in:
      temporaryDirectoryResource[IO]("SSLContextServiceTest-").use: directory =>
          val file = directory / "truststore.p12"
          val httpsConfig = HttpsConfig(
            trustStoreRefs = Seq(TrustStoreRef(file, SecretString("jobscheduler"))))
          file := "no keystore"
          SSLContextService.service(httpsConfig, settings).use_
            .attempt.map:
              case Left(problem) => assert(problem.toString.contains("Cannot load keystore"))
              case o => fail(s"Expected Exception was not thrown: $o")

    "Failed reload keeps the previous SSLContext, a later good file replaces it" in:
      temporaryDirectoryResource[IO]("SSLContextServiceTest-").use: directory =>
        val file = directory / "truststore.p12"
        val httpsConfig = HttpsConfig(
          trustStoreRefs = Seq(TrustStoreRef(file, SecretString("jobscheduler"))))
        PekkoWebServerTest.TrustStoreResource.copyToFile(file, REPLACE_EXISTING)
        SSLContextService.service(httpsConfig, settings).use: service =>
          IO.blocking:
              val context1 = service.sslContext.get

              file := "no keystore"
              sleep(2.s)
              assert(service.sslContext.get eq context1)

              PekkoWebServerTest.TrustStoreResource.copyToFile(file, REPLACE_EXISTING)
              val until = now + 99.s
              while now < until && (service.sslContext.get eq context1) do
                sleep(100.ms)
              ScalaTestUtils.awaitAndAssert(!(service.sslContext.get eq context1))
  }

  "Certificate events" - {
    // The certificates are read from PEM files, which can contain multiple certificates
    def withTrustStoreFile[A](body: (java.nio.file.Path, HttpsConfig) => IO[A]): IO[A] =
      temporaryDirectoryResource[IO]("SSLContextServiceTest-").use: directory =>
        val file = directory / "truststore.pem"
        file := testCertPem
        body(file, HttpsConfig(trustStoreRefs = Seq(TrustStoreRef(file, SecretString("")))))

    def until[A](ref: Ref[IO, A])(predicate: A => Boolean): IO[A] =
      val until = now + 99.s
      def loop: IO[A] =
        ref.get.flatMap: a =>
          if predicate(a) || now >= until then IO.pure(a) else loop.delayBy(100.ms)
      loop

    // The certificates of a trust store have the role Trusted
    def trusted(cert: X509Cert) = CertificateWithRole(cert, Trusted)
    val testFingerprint = testCert.sha256Fingerprint

    def toSubagentEvent(event: CertificateEvent): SubagentEvent =
      event match
        case CertificateAdded(role, certificate) => SubagentCertificateAdded(role, certificate)
        case CertificateRemoved(role, fingerprint) => SubagentCertificateRemoved(role, fingerprint)

    /** Runs eventCalcStream in the background, applies its EventCalcs to `state`
      * and collects the emitted events. `calls` counts the EventCalcs.
      * Each EventCalc waits for `gate` before it is applied. */
    def journal(
      service: SSLContextService,
      state: Ref[IO, SubagentState],
      emitted: Ref[IO, Vector[KeyedEvent[SubagentEvent]]],
      calls: Ref[IO, Int],
      gate: IO[Unit] = IO.unit)
    : IO[Unit] =
      service.eventCalcStream[SubagentState, SubagentEvent](
        storedCertificates = _.certificates,
        toEvents = (_, events) => events.map(event => NoKey <-: toSubagentEvent(event)))
      .evalMap: eventCalc =>
        for
          _ <- gate
          aggregate <- state.get
          events <- IO:
            eventCalc.calculateEventList(
              EventColl[SubagentState, SubagentEvent](aggregate, ts"2025-01-01T00:00:00Z", 0.s)
            ).orThrow
          _ <- state.set(aggregate.applyKeyedEvents(events).orThrow)
          _ <- emitted.update(_ ++ events)
          _ <- calls.update(_ + 1)
        yield ()
      .compile.drain

    "eventCalcStream emits the difference to the stored certificates, then the changes" in:
      withTrustStoreFile: (file, httpsConfig) =>
        for
          state <- Ref[IO].of(SubagentState.empty.copy(certificates = Set(trusted(otherCert))))
          emitted <- Ref[IO].of(Vector.empty[KeyedEvent[SubagentEvent]])
          calls <- Ref[IO].of(0)
          result <- SSLContextService.service(httpsConfig, settings).use: service =>
            journal(service, state, emitted, calls).background.surround:
              for
                _ <- IO(assert(service.certificates == Set(trusted(testCert))))
                // otherCert is stored, but no longer loaded. testCert is loaded, but not stored.
                a <- until(emitted)(_.sizeIs >= 2)
                _ <- IO(assert(a == Vector(
                  NoKey <-: SubagentCertificateRemoved(Trusted, otherCert.sha256Fingerprint),
                  NoKey <-: SubagentCertificateAdded(Trusted, testCert))))

                _ <- IO.blocking(file := testCertPem + otherCertPem)
                a <- until(emitted)(_.sizeIs >= 3)
                _ <- IO(assert(a.drop(2) ==
                  Vector(NoKey <-: SubagentCertificateAdded(Trusted, otherCert))))
                _ <- IO(assert(service.certificates == Set(trusted(testCert), trusted(otherCert))))

                _ <- IO.blocking(file := otherCertPem)
                a <- until(emitted)(_.sizeIs >= 4)
                _ <- IO(assert(a.drop(3) ==
                  Vector(NoKey <-: SubagentCertificateRemoved(Trusted, testFingerprint))))
              yield
                assert(service.certificates == Set(trusted(otherCert)))
        yield result

    "Nothing is emitted when the loaded certificates are already stored" in:
      withTrustStoreFile: (_, httpsConfig) =>
        for
          state <- Ref[IO].of(SubagentState.empty.copy(certificates = Set(trusted(testCert))))
          emitted <- Ref[IO].of(Vector.empty[KeyedEvent[SubagentEvent]])
          calls <- Ref[IO].of(0)
          result <- SSLContextService.service(httpsConfig, settings).use: service =>
            journal(service, state, emitted, calls).background.surround:
              // Wait for the initial EventCalc, which is the only one
              until(calls)(_ >= 1).flatMap: n =>
                emitted.get.map(a => assert(n == 1 && a.isEmpty))
        yield result

    "A blocked consumer does not delay the reload, then it gets the latest certificates" in:
      withTrustStoreFile: (file, httpsConfig) =>
        def untilCertificates(service: SSLContextService, expected: Set[CertificateWithRole])
        : IO[Unit] =
          val until = now + 99.s
          def loop: IO[Unit] =
            IO.defer:
              if service.certificates == expected || now >= until then
                IO(assert(service.certificates == expected))
              else
                loop.delayBy(100.ms)
          loop

        for
          state <- Ref[IO].of(SubagentState.empty)
          emitted <- Ref[IO].of(Vector.empty[KeyedEvent[SubagentEvent]])
          calls <- Ref[IO].of(0)
          gate <- Deferred[IO, Unit]
          result <- SSLContextService.service(httpsConfig, settings).use: service =>
            journal(service, state, emitted, calls, gate.get).background.surround:
              for
                // The consumer is blocked with the first EventCalc. Two reloads must not wait.
                _ <- IO.blocking(file := testCertPem + otherCertPem)
                _ <- untilCertificates(service, Set(trusted(testCert), trusted(otherCert)))
                _ <- IO.blocking(file := otherCertPem)
                _ <- untilCertificates(service, Set(trusted(otherCert)))

                // The released consumer skips the intermediate certificates
                _ <- gate.complete(())
                a <- until(emitted)(_.sizeIs >= 3)
                n <- calls.get
                finalState <- state.get
              yield
                assert(a == Vector(
                  NoKey <-: SubagentCertificateAdded(Trusted, testCert),
                  NoKey <-: SubagentCertificateRemoved(Trusted, testFingerprint),
                  NoKey <-: SubagentCertificateAdded(Trusted, otherCert)))
                assert(n == 2)
                assert(finalState.certificates == Set(trusted(otherCert)))
        yield result

    "The eventCalcStream ends when the service stops" in:
      withTrustStoreFile: (_, httpsConfig) =>
        SSLContextService.service(httpsConfig, settings).allocated.flatMap: (service, release) =>
          service.eventCalcStream[SubagentState, SubagentEvent](
            storedCertificates = _.certificates,
            toEvents = (_, events) => events.map(event => NoKey <-: toSubagentEvent(event)))
          .compile.count
          .start
          .flatMap: fiber =>
            release *> fiber.joinWithNever.timeout(99.s)
          .map(n => assert(n <= 1)) // 0 if stopped before the first element

    "The Provider interface returns the certificates" in:
      withTrustStoreFile: (_, httpsConfig) =>
        SSLContextService.service(httpsConfig, settings).use: service =>
          IO:
            val provider: SSLContextProvider = service
            assert(provider.certificates == Set(trusted(testCert)))

    "Without stores there are no certificates" in:
      SSLContextService.service(HttpsConfig.empty, settings).use: service =>
        IO(assert(service.certificates.isEmpty))
  }

  "Server, client and trusted certificates" - {
    // Two different key stores with private keys
    val serverKeyStoreResource = PekkoWebServerTest.KeyStoreResource
    val clientKeyStoreResource = JavaResource(getClass.getClassLoader,
      "js7/common/pekkohttp/https/test2-resources/private/https-keystore.p12")

    def keyStoreRef(file: java.nio.file.Path) =
      KeyStoreRef(file, None, SecretString("jobscheduler"), SecretString("jobscheduler"))

    def withStores[A](body: (java.nio.file.Path, java.nio.file.Path, java.nio.file.Path, HttpsConfig) => IO[A])
    : IO[A] =
      temporaryDirectoryResource[IO]("SSLContextServiceTest-").use: directory =>
        val serverFile = directory / "server.p12"
        val clientFile = directory / "client.p12"
        val trustFile = directory / "truststore.pem"
        serverKeyStoreResource.copyToFile(serverFile)
        clientKeyStoreResource.copyToFile(clientFile)
        trustFile := testCertPem
        body(serverFile, clientFile, trustFile, HttpsConfig(
          keyStoreRef = Some(keyStoreRef(serverFile)),
          clientKeyStoreRef = Some(keyStoreRef(clientFile)),
          trustStoreRefs = Seq(TrustStoreRef(trustFile, SecretString("")))))

    def subjects(service: SSLContextService, role: js7.base.io.https.CertificateRole) =
      service.certificates.filter(_.role == role).map(_.certificate.signersDistinguishedName.string)

    def until(condition: => Boolean): IO[Unit] =
      val deadline = now + 99.s
      def loop: IO[Unit] =
        IO.defer:
          if condition || deadline.isOverdue() then IO(assert(condition))
          else loop.delayBy(100.ms)
      loop

    "One service provides all roles" in:
      withStores: (_, _, _, httpsConfig) =>
        SSLContextService.service(httpsConfig, settings).use: service =>
          IO:
            assert(subjects(service, Server).size == 1 &&
              subjects(service, Server).head.contains("WebServerTest"))
            assert(subjects(service, Client).size == 1 &&
              subjects(service, Client).head.contains("WebServerHttpsChangeTest"))
            assert(service.certificates.filter(_.role == Trusted) == Set(
              CertificateWithRole(testCert, Trusted)))
            // Different key stores: different SSLContexts
            assert(service.sslContext.get ne service.serverSSLContext.get)

    "A changed trust store replaces both SSLContexts, the key stores' certificates stay" in:
      withStores: (_, _, trustFile, httpsConfig) =>
        SSLContextService.service(httpsConfig, settings).use: service =>
          val sslContext = service.sslContext.get
          val serverSSLContext = service.serverSSLContext.get
          val keyCertificates = service.certificates.filter(_.role != Trusted)
          for
            _ <- IO.blocking(trustFile := testCertPem + otherCertPem)
            _ <- until(service.certificates.count(_.role == Trusted) == 2)
          yield
            // Trust managers are shared by both contexts, so both must have been replaced
            assert(service.sslContext.get ne sslContext)
            assert(service.serverSSLContext.get ne serverSSLContext)
            assert(service.certificates.filter(_.role != Trusted) == keyCertificates)

    "A changed server key store replaces the server certificate only" in:
      withStores: (serverFile, _, _, httpsConfig) =>
        SSLContextService.service(httpsConfig, settings).use: service =>
          val clientCertificates = service.certificates.filter(_.role == Client)
          val serverCertificates = service.certificates.filter(_.role == Server)
          for
            // The server now has the key store of the client
            _ <- IO.blocking(clientKeyStoreResource.copyToFile(serverFile, REPLACE_EXISTING))
            _ <- until(service.certificates.filter(_.role == Server) != serverCertificates)
          yield
            assert(service.certificates.filter(_.role == Client) == clientCertificates)
            assert(subjects(service, Server) == subjects(service, Client))
  }
