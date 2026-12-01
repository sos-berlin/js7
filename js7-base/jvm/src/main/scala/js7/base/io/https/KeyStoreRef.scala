package js7.base.io.https

import cats.syntax.traverse.*
import com.typesafe.config.Config
import java.net.URL
import java.nio.file.Path
import js7.base.configutils.Configs.*
import js7.base.convert.AsJava.StringAsPath
import js7.base.generic.SecretString
import js7.base.problem.{Checked, Problem}
import js7.base.utils.ScalaUtils.syntax.RichBoolean

/** To provide a client certificate to server.
  * @author Joacim Zschimmer
  */
final case class KeyStoreRef(
  url: URL,
  alias: Option[String],
  /** Password for file */
  storePassword: SecretString,
  /** PKCS#12 key password */
  keyPassword: SecretString)
extends StoreRef:

  override def toString = s"KeyStore $url"


object KeyStoreRef:
  def apply(
    file: Path,
    alias: Option[String] = None,
    /** Password for file */
    storePassword: SecretString,
    /** PKCS#12 key password */
    keyPassword: SecretString)
  : KeyStoreRef
  = new KeyStoreRef(file.toUri.toURL, alias, storePassword, keyPassword)

  def clientAndCommonFromConfig(config: Config, configDirectory: Path)
  : Checked[(client: Option[KeyStoreRef], common: Option[KeyStoreRef])] =
    config.hasPath("js7.web.https.keystore").thenSome:
      config.checkedPath("js7.web.https.keystore"): path =>
        fromSubconfig(config.getConfig(path),
          defaultFile = configDirectory.resolve("private/https-keystore.p12"))
    .sequence.flatMap: common =>
      config.hasPath("js7.web.https.client-keystore").thenSome:
        fromSubconfig(config.getConfig("js7.web.https.client-keystore"),
          defaultFile = configDirectory.resolve("private/https-client-keystore.p12"))
      .sequence.map: client =>
        client.orElse(common) -> common

  /** The key store for outgoing connections: the client-keystore, or else the keystore. */
  def clientFromConfig(config: Config, configDirectory: Path): Checked[KeyStoreRef] =
    clientAndCommonFromConfig(config, configDirectory).flatMap:
      _.client.toRight(Problem("Missing configuration key 'js7.web.https.keystore'"))

  def fromSubconfig(subconfig: Config, defaultFile: Path): Checked[KeyStoreRef] =
    subconfig.checkedPath("store-password")(path =>
      Right(
        KeyStoreRef(
          subconfig.as[Path]("file", defaultFile).toAbsolutePath,
          subconfig.optionAs[String]("alias"),
          storePassword = subconfig.as[SecretString](path),
          keyPassword = subconfig.as[SecretString]("key-password"))))
