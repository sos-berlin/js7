package js7.tests.https

import java.io.ByteArrayInputStream
import java.net.URL
import java.nio.charset.StandardCharsets.UTF_8
import java.security.KeyStore
import java.security.cert.{Certificate, CertificateFactory, X509Certificate}
import java.util.concurrent.TimeUnit.SECONDS
import js7.base.BuildInfo
import js7.base.auth.{Admission, DistinguishedName, UserAndPassword}
import js7.base.generic.SecretString
import js7.base.io.https.CertificateRole.{Client, Server, Trusted}
import js7.base.io.https.{CertificateRole, HttpsConfig, KeyStoreRef}
import js7.base.thread.CatsBlocking.syntax.*
import js7.base.time.ScalaTime.*
import js7.base.utils.AutoClosing.autoClosing
import js7.data.cluster.ClusterEvent.ClusterCoupled
import js7.data.node.Js7ServerId
import js7.data.order.OrderEvent.OrderFinished
import js7.data.order.{FreshOrder, OrderId}
import js7.data.server.ServerSettingEvent.CertificateAdded
import js7.data.server.{ServerSettingPath, ServerSettingState}
import js7.data.workflow.WorkflowPath
import js7.data_for_java.auth.JAdmission
import js7.proxy.javaapi.JProxyContext
import js7.tester.ScalaTestUtils.awaitAndAssert
import js7.tests.https.ControllerHttpsStandardTests.*
import js7.tests.testenv.DirectoryProvider.toLocalSubagentId
import scala.jdk.CollectionConverters.*

/**
  * @author Joacim Zschimmer
  */
private[https] trait ControllerHttpsStandardTests extends HttpsTestBase:

  override protected def waitUntilReady = false

  "Controller and Agents use https://" in:
    assert(controller.localUri.string.startsWith("https://"))
    // Referencing agents implicitly starts them (before controller)
    assert(agents.forall(_.localUri.string.startsWith("https://")))

  if useCluster then
    "ClusterCoupled" in:
      backupController
      controller.waitUntilReady()
      controller.eventWatch.await[ClusterCoupled]()
  else
    "waitUntilReady" in:
      controller.waitUntilReady()

  "Controller uses https://" in:
    assert(controller.localUri.string.startsWith("https://"))

  protected def addTestsForCredentials(
    credentials: Option[UserAndPassword] = standardUserAndPassword)
  : Unit =
  "Standard tests" - {
    "overview" in:
      val overview = httpControllerApi.overview.await(99.s)
      assert(overview.buildId == BuildInfo.buildId)

    "Login" in:
      httpControllerApi.login_(credentials).await(99.s)

    "Run a job" in:
      httpControllerApi.addOrder(FreshOrder(OrderId("TEST"), WorkflowPath("TEST-WORKFLOW")))
        .await(99.s)
      controller.eventWatch.await[OrderFinished]()

    "The Controller's and the Subagent's certificates are journaled with their roles" in:
      val subagentPath = ServerSettingPath.subagent(toLocalSubagentId(agentPaths.head))
      controller.eventWatch.await[CertificateAdded](_.key == ServerSettingPath.primaryController)
      controller.eventWatch.await[CertificateAdded](_.key == subagentPath)
      val controllerState = controller.controllerState()
      def subjects(path: ServerSettingPath, role: CertificateRole) =
        controllerState.keyTo(ServerSettingState)(path).certificates
          .filter(_.role == role)
          .map(o => subjectOf(o.certificate.x509Certificate))

      // The Controller has no separate client key store, so its certificate is the client's, too
      assert(subjects(ServerSettingPath.primaryController, Server) contains PrimaryControllerSubject)
      assert(subjects(ServerSettingPath.primaryController, Client) contains PrimaryControllerSubject)
      assert(subjects(subagentPath, Server) contains AgentSubject)
      assert(subjects(subagentPath, Client) contains AgentSubject)

    "JControllerProxy provides the HTTPS certificates of the Controller and the Subagent" in:
      val subagentPath = ServerSettingPath.subagent(toLocalSubagentId(agentPaths.head))
      val proxyContext = JProxyContext(httpsConfig = controllerApiHttpsConfig)
      try
        val api = proxyContext.newControllerApi(
          List(JAdmission(Admission(controller.localUri, credentials))).asJava)
        try
          val proxy = api.startProxy().get(99, SECONDS)
          try
            def proxyCertificates: Map[Js7ServerId, Set[(CertificateRole, X509Certificate)]] =
              proxy.httpsCertificates.asScala.toVector
                .groupMap(_.serverId)(o => o.role -> o.certificate)
                .view.mapValues(_.toSet).toMap

            // The certificates configured for each server, with the role of their key store or
            // trust store, loaded independently of JS7's loader with Java's KeyStore
            val expected = Map[Js7ServerId, Set[(CertificateRole, X509Certificate)]](
              Js7ServerId.primaryController ->
                configuredCertificates(controller.conf.httpsConfig),
              subagentPath.serverId ->
                configuredCertificates(agents.head.conf.subagentConf.httpsConfig))

            // The Proxy mirrors the Controller's state, maybe with a delay.
            // The passive backup Controller has no certificates, because it has never been active.
            awaitAndAssert(proxyCertificates == expected)

            // The own certificates (here, without separate client key store, the same for both)
            def subjects(serverId: Js7ServerId, role: CertificateRole) =
              proxy.httpsCertificates.asScala
                .filter(o => o.serverId == serverId && o.role == role)
                .map(o => subjectOf(o.certificate))
            assert(subjects(Js7ServerId.primaryController, Server) == Seq(PrimaryControllerSubject))
            assert(subjects(Js7ServerId.primaryController, Client) == Seq(PrimaryControllerSubject))
            assert(subjects(subagentPath.serverId, Server) == Seq(AgentSubject))
            assert(subjects(subagentPath.serverId, Client) == Seq(AgentSubject))

            // Sorted by server (Controller first), role and subject
            val certificates = proxy.httpsCertificates.asScala.toVector
            assert(certificates.map(_.serverId).distinct ==
              Vector(Js7ServerId.primaryController, subagentPath.serverId))
            assert(certificates.map(o => o.serverId.toString -> o.role.ordinal) ==
              certificates.map(o => o.serverId.toString -> o.role.ordinal)
                .sortBy((server, role) => (server != Js7ServerId.primaryController.toString, role)))
            for role <- CertificateRole.values do
              val dns = certificates
                .filter(o => o.serverId == Js7ServerId.primaryController && o.role == role)
                .map(o => subjectOf(o.certificate))
              assert(dns == dns.sortBy(_.string))
          finally
            proxy.stop().get(99, SECONDS)
        finally
          api.stop().get(99, SECONDS)
      finally
        proxyContext.close()

    "logout" in:
      httpControllerApi.logout().await(99.s)
  }


private object ControllerHttpsStandardTests:

  private val PrimaryControllerSubject = DistinguishedName(
    "CN=Primary Controller, DC=primary-controller, DC=DirectoryProvider, DC=tests, DC=js7, DC=sh")
  private val AgentSubject = DistinguishedName(
    "CN=Agent, DC=agent, DC=DirectoryProvider, DC=tests, DC=js7, DC=sh")

  private def subjectOf(certificate: X509Certificate): DistinguishedName =
    DistinguishedName(certificate.getSubjectX500Principal.getName)

  /** The certificates with the role of the store they are configured in, loaded with Java's
    * KeyStore: the certificate chains of the private key entries (restricted to the alias) of the
    * server key store (Server) and of the client key store (Client), and the trusted
    * certificates of the trust stores (Trusted). */
  private def configuredCertificates(httpsConfig: HttpsConfig)
  : Set[(CertificateRole, X509Certificate)] =
    def chains(ref: Option[KeyStoreRef]): Seq[Certificate] =
      ref.toList.flatMap: ref =>
        val keyStore = loadKeyStore(ref.url, ref.storePassword)
        keyStore.aliases.asScala.toSeq
          .filter(alias => ref.alias.forall(_ == alias) && keyStore.isKeyEntry(alias))
          .flatMap(alias => Option(keyStore.getCertificateChain(alias)).toSeq.flatten)

    val trusted: Seq[Certificate] =
      httpsConfig.trustStoreRefs.flatMap: ref =>
        val keyStore = loadKeyStore(ref.url, ref.storePassword)
        keyStore.aliases.asScala.toSeq
          .filter(keyStore.isCertificateEntry)
          .map(keyStore.getCertificate)

    (chains(httpsConfig.serverKeyStoreRef).map(Server -> _) ++
      chains(httpsConfig.clientKeyStoreRef).map(Client -> _) ++
      trusted.map(Trusted -> _)
    ).collect:
      case (role, o: X509Certificate) => role -> o
    .toSet

  /** Loads a PKCS#12 key store or a PEM file with certificates. */
  private def loadKeyStore(url: URL, password: SecretString): KeyStore =
    val bytes = autoClosing(url.openStream())(_.readAllBytes())
    val keyStore = KeyStore.getInstance(KeyStore.getDefaultType)
    if String(bytes, UTF_8).startsWith("-----BEGIN") then
      keyStore.load(null, null)
      for (cert, i) <- CertificateFactory.getInstance("X.509")
        .generateCertificates(ByteArrayInputStream(bytes)).asScala.zipWithIndex
      do
        keyStore.setCertificateEntry(s"pem-$i", cert)
    else
      password.provideCharArray: chars =>
        keyStore.load(ByteArrayInputStream(bytes), chars)
    keyStore
