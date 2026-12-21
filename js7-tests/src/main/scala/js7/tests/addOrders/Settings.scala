package js7.tests.addOrders

import com.typesafe.config.ConfigFactory
import java.nio.file.{Files, Path}
import js7.base.convert.AsJava.StringAsPath
import js7.base.io.https.HttpsConfig
import js7.base.auth.{Admission, UserAndPassword, UserId}
import js7.base.config.Js7Config
import js7.base.generic.SecretString
import js7.base.utils.CatsUtils.*
import js7.base.web.Uri
import js7.common.commandline.CommandLineArguments
import js7.common.configuration.BasicConfiguration
import js7.data.workflow.WorkflowPath

private final case class Settings(
  workflowPath: WorkflowPath,
  orderCount: Int,
  admissions: Nel[Admission],
  httpsConfig: HttpsConfig = HttpsConfig.empty)
extends BasicConfiguration:
  val config = Js7Config.defaultConfig

  val name = "TestAddOrders"


private object Settings:

  def parseArguments(args: Seq[String]): Settings =
    CommandLineArguments.parse(args)(fromCommandLine)

  def fromCommandLine(args: CommandLineArguments): Settings =
    val maybeUserAndPassword = args.optionAs[String]("--user=").map: string =>
      string.split(":", 2) match
        case Array(u, password) => UserAndPassword(UserId(u), SecretString(password))
        case Array(u) => UserAndPassword(UserId(u), SecretString.empty)

    val httpsConfig = args.optionAs[Path]("--config-directory=")
      .fold(HttpsConfig.empty): configDir =>
        val file = configDir.resolve("private/private.conf")
        val dir = configDir.toAbsolutePath
        val conf = ConfigFactory
          .parseMap(java.util.Map.of("js7.config-directory", dir.toString))
          .withFallback:
            if Files.exists(file) then
              ConfigFactory.parseFile(file.toFile)
            else
              ConfigFactory.empty
          .resolve()
        HttpsConfig.fromConfig(conf, dir)

    Settings(
      args.as[WorkflowPath]("--workflow="),
      args.as[Int]("--count=", 1),
      args.nelAs[Uri]("--controller=").map(Admission(_, maybeUserAndPassword)),
      httpsConfig)
