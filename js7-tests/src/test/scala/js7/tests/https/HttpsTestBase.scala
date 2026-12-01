package js7.tests.https

import cats.syntax.option.*
import com.typesafe.config.ConfigFactory
import java.nio.file.Files.{createTempFile, delete}
import js7.base.auth.{Admission, UserAndPassword, UserId}
import js7.base.configutils.Configs.*
import js7.base.generic.SecretString
import js7.base.io.JavaResource
import js7.base.io.file.FileUtils.syntax.RichPath
import js7.base.io.https.{HttpsConfig, KeyStoreRef, SSLContextProvider}
import js7.base.io.process.Processes.ShellFileExtension as sh
import js7.base.problem.Checked.Ops
import js7.base.system.ServerOperatingSystem.operatingSystem
import js7.base.test.OurTestSuite
import js7.base.thread.CatsBlocking.syntax.*
import js7.base.time.ScalaTime.DurationRichInt
import js7.base.utils.CatsUtils.Nel
import js7.base.utils.Closer.syntax.RichClosersAutoCloseable
import js7.base.utils.ScalaUtils.syntax.*
import js7.base.web.Uri
import js7.common.pekkoutils.ProvideActorSystem
import js7.common.utils.FreeTcpPortFinder.findFreeTcpPort
import js7.controller.client.PekkoHttpControllerApi
import js7.core.command.CommandMeta
import js7.data.agent.AgentPath
import js7.data.cluster.ClusterWatchId
import js7.data.controller.ControllerCommand
import js7.data.job.RelativePathExecutable
import js7.data.workflow.{WorkflowParser, WorkflowPath}
import js7.tests.https.HttpsTestBase.*
import js7.tests.testenv.DirectoryProvider.{ExportedControllerTrustStoreRef, ExportedControllerTrustStoreResource}
import js7.tests.testenv.{ControllerAgentForScalaTest, ControllerEnv, DirectorEnv, DirectoryProvider}
import org.scalatest.BeforeAndAfterAll
import scala.concurrent.duration.*

/**
  * Controller and Agent with server-side HTTPS.
  *
  * @author Joacim Zschimmer
  */
private[https] trait HttpsTestBase
extends OurTestSuite, BeforeAndAfterAll, ControllerAgentForScalaTest, ProvideActorSystem:

  override protected final def provideAgentHttpsCertificate = true
  protected def provideControllerClientCertificate = false
  protected def useCluster = true
  //protected def useLegacyServiceClusterWatch = false

  override protected final lazy val controllerHttpPort = None
  override protected final lazy val controllerHttpsPort = Some(findFreeTcpPort())
  override protected final lazy val controllerTrustStores =
    provideControllerClientCertificate.thenList(ExportedClientTrustStoreResource) ::: ExportedBackupTrustStoreResource :: Nil
  private final lazy val agentHttpsPort = findFreeTcpPort()
  override protected final lazy val agentPorts = agentHttpsPort :: Nil
  private lazy val backupHttpsPort = findFreeTcpPort()
  override protected lazy val config = ConfigFactory.empty  // for ProviderActorSystem
  protected def extraDistringuishedNameUserAndPassword = none[UserAndPassword]

  private val backupUserAndPassword = UserAndPassword(
    UserId("Controller"),
    SecretString("BACKUP-CONTROLLER-PASSWORD"))

  protected final val otherUserAndPassword = UserAndPassword(UserId("OTHER") -> SecretString("OTHER-PASSWORD"))

  override protected lazy val controllerConfig =
    val dn = "CN=Test client,DC=test-client,DC=HttpsTestBase,DC=tests,DC=js7,DC=sh"
    ((useCluster ?
      config"""
      js7.journal.cluster {
        nodes {
          Primary: "https://localhost:${controllerHttpsPort.get}"
          Backup: "https://localhost:$backupHttpsPort"
        }
      }""") ++
        Some(config"""
          js7.web.server.auth.invalid-authentication-delay = 10.ms
          js7.web.server.auth.https-client-authentication = $controllerHttpsMutual
          js7.auth.users {
            Controller {
              distinguished-names = [ "CN=Backup Controller,DC=backup-controller,DC=HttpsTestBase,DC=tests,DC=js7,DC=sh" ]
              password = "plain:PRIMARY-CONTROLLER-PASSWORD"
              permissions = [ ReadMetrics ]
            }
            TEST {
              distinguished-names = [ "$dn" ]
              password = "plain:TEST-PASSWORD"
            }
            "${otherUserAndPassword.userId.string}" {
              password = "plain:${otherUserAndPassword.password.string}"
            }
          }
        """) ++
        extraDistringuishedNameUserAndPassword.map(uw => config"""
          js7.auth.users {
            "${uw.userId.string}" {
              distinguished-names = [ "$dn" ]
              password = "plain:${uw.password.string}"
            }
          }""") ++
        (!controllerHttpsMutual ? config"""
          js7.auth.cluster.password = "BACKUP-CONTROLLER-PASSWORD"
          """)
    ).reduce(_.withFallback(_))

  private lazy val clientKeyStore = createTempFile(getClass.getSimpleName + "-keystore-", ".p12")
  protected def clientKeyAlias: Option[String] = None

  private lazy val backupDirectoryProvider = new DirectoryProvider(
    agentPaths = Nil,
    controllerConfig = config"""
      js7.journal.cluster.node.is-backup = yes
      js7.web.server.auth.https-client-authentication = $controllerHttpsMutual
      js7.auth.users {
        Controller {
          distinguished-names = [ "CN=Primary Controller,DC=primary-controller,DC=DirectoryProvider,DC=tests,DC=js7,DC=sh" ]
          password = "plain:${backupUserAndPassword.password.string}"
          permissions = [ ReadMetrics ]
        }
      }
    """.withFallback(
      if controllerHttpsMutual then
        ConfigFactory.empty
      else config"""
        js7.auth.users.TEST.password = "plain:TEST-PASSWORD"
        js7.auth.cluster.password = "PRIMARY-CONTROLLER-PASSWORD" """),
    controllerKeyStore = Some(BackupKeyStoreResource),
    controllerTrustStores = ExportedControllerTrustStoreResource :: Nil,
    agentHttps = true,
    agentHttpsMutual = provideControllerClientCertificate,
    testName = Some(getClass.simpleScalaName + "-Backup"))

  protected final lazy val backupController =
    backupDirectoryProvider.newController(httpPort = None, httpsPort = Some(backupHttpsPort))

  protected final val standardUserAndPassword: Option[UserAndPassword] =
    (!controllerHttpsMutual || extraDistringuishedNameUserAndPassword.isDefined) ?
      UserAndPassword(UserId("TEST"), SecretString("TEST-PASSWORD"))

  /** The client's key store and trust store for accessing the Controller. */
  protected final lazy val controllerApiHttpsConfig: HttpsConfig =
    HttpsConfig(
      clientKeyStoreRef = Some(KeyStoreRef(clientKeyStore,
        alias = clientKeyAlias,
        storePassword = SecretString("jobscheduler"),
        keyPassword = SecretString("jobscheduler"))),
      trustStoreRefs = ExportedControllerTrustStoreRef :: Nil)

  private lazy val controllerApiSslContextProvider =
    SSLContextProvider.static(controllerApiHttpsConfig)

  protected final lazy val httpControllerApi =
    new PekkoHttpControllerApi(
      controller.localUri,
      standardUserAndPassword,
      actorSystem,
      config,
      controllerApiSslContextProvider
    ).closeWithCloser

  override protected lazy val clusterWatchServiceResource =
    useCluster ?
      DirectoryProvider.clusterWatchServiceResource(
        ClusterWatchId(getClass.simpleScalaName + "-ClusterWatch"),
        Nel.of(
          Admission(
            Uri(s"https://localhost:${controllerHttpsPort.get}"),
            standardUserAndPassword),
          Admission(
            Uri(s"https://localhost:$backupHttpsPort"),
            Some(backupUserAndPassword))),
        controllerApiSslContextProvider)

  protected def serverKeyAlias: Option[String] = None
  override protected final def agentHttps = true
  protected final val agentPaths = AgentPath("TEST-AGENT") :: Nil
  protected final val items = Seq(TestWorkflow)

  override def beforeAll() =
    clientKeyStore := ClientKeyStoreResource.contentBytes
    provideAgentConfiguration(directoryProvider.agentEnvs(0))
    provideControllerConfiguration(directoryProvider.controllerEnv)
    // We have provided our own certificates: backupDirectoryProvider.controller.provideHttpsCertificates()

    super.beforeAll()

  override def afterAll() =
    try
      // Don't use (unavailable) HTTPS to shutdown Controller, use direct call:
      controller.runningController.shutdown(
        ControllerCommand.ShutDown(),
        CommandMeta.test("HttpsTestBase afterAll")
      ).await(99.s)

      if useCluster then
        backupController.stop.await(99.s)
        backupDirectoryProvider.close()

      close()
      delete(clientKeyStore)
    finally
      super.afterAll()


private[https] object HttpsTestBase:
  /* Following resources have been generated with the command line:
     js7-common/src/main/resources/js7/common/pekkohttp/https/generate-self-signed-ssl-certificate-test-keystore.sh \
        --alias=client \
        --distinguished-name="CN=Test client, DC=test-client, DC=HttpsTestBase, DC=tests, DC=js7, DC=sh" \
        --host=localhost \
        --prefix="client-" \
        --config-directory=js7-tests/src/test/resources/js7/tests/https/resources
   */
  private val ClientKeyStoreResource = JavaResource("js7/tests/https/resources/private/client-https-keystore.p12")
  private val ExportedClientTrustStoreResource = JavaResource("js7/tests/https/resources/export/client-https-truststore.p12")

  /* js7-common/src/main/resources/js7/common/pekkohttp/https/generate-self-signed-ssl-certificate-test-keystore.sh \
        --alias=backup-controller \
        --distinguished-name="CN=Backup Controller, DC=backup-controller, DC=HttpsTestBase, DC=tests, DC=js7, DC=sh" \
        --host=localhost \
        --prefix="backup-controller-" \
        --config-directory=js7-tests/src/test/resources/js7/tests/https/resources
   */
  private val BackupKeyStoreResource = JavaResource("js7/tests/https/resources/private/backup-controller-https-keystore.p12")
  private val ExportedBackupTrustStoreResource = JavaResource("js7/tests/https/resources/export/backup-controller-https-truststore.p12")

  private val TestWorkflow = WorkflowParser.parse(WorkflowPath("TEST-WORKFLOW"), s"""
    define workflow {
      execute executable="TEST$sh", agent="TEST-AGENT";
    }""").orThrow

  private def provideAgentConfiguration(agent: DirectorEnv): Unit =
    agent.writeExecutable(RelativePathExecutable(s"TEST$sh"), operatingSystem.sleepingShellScript(0.seconds))

  private def provideControllerConfiguration(controller: ControllerEnv): Unit =
    controller.configDir / "private" / "private.conf" ++= """
      |js7.auth.users {
      |  TEST-USER: "plain:TEST-PASSWORD"
      |}
      |""".stripMargin
