package js7.base.io.https

import com.typesafe.config.Config
import java.nio.file.Path
import js7.base.problem.Checked.Ops

/** HTTPS key stores and trust stores.
  *
  * @param serverKeyStoreRef the key store for incoming connections (the server certificate).
  * @param clientKeyStoreRef the key store for outgoing connections (the client certificate).
  * @param trustStoreRefs the certificates trusted for outgoing and incoming connections
  */
final case class HttpsConfig private(
  serverKeyStoreRef: Option[KeyStoreRef] = None,
  clientKeyStoreRef: Option[KeyStoreRef] = None,
  trustStoreRefs: Seq[TrustStoreRef] = Nil):

  def isEmpty: Boolean =
    clientKeyStoreRef.isEmpty && trustStoreRefs.isEmpty && serverKeyStoreRef.isEmpty

  /** All key stores and trust stores, each only once. */
  def storeRefs: Vector[StoreRef] =
    (clientKeyStoreRef.toVector ++ serverKeyStoreRef ++ trustStoreRefs).distinct

  /** The files of all key stores and trust stores. */
  def files: Vector[Path] =
    storeRefs.flatMap(_.toFile)

  override def toString =
    s"HttpsConfig(${
      locally:
        if clientKeyStoreRef.exists(serverKeyStoreRef.contains) then
          s"keyStoreRef=${serverKeyStoreRef.get}" :: Nil
        else
          clientKeyStoreRef.map(o => s"clientKeyStoreRef=$o").toList :::
            serverKeyStoreRef.map(o => s"serverKeyStoreRef=$o").toList
      .concat:
        trustStoreRefs.map(o => s"trustStoreRef=$o").toList
      .mkString(" ")
    })"


object HttpsConfig:
  val empty: HttpsConfig = HttpsConfig()

  /** Use named arguments!
    *
    * @param keyStoreRef the server's key store, used for outgoing connections (as client), too,
    *                    if `clientKeyStoreRef` is missing (like `js7.web.https.keystore`).
    * @param clientKeyStoreRef the key store for outgoing connections only
    *                          (like `js7.web.https.client-keystore`).
    *                          A pure client sets only this. */
  def apply(
    keyStoreRef: Option[KeyStoreRef] = None,
    clientKeyStoreRef: Option[KeyStoreRef] = None,
    trustStoreRefs: Seq[TrustStoreRef] = Nil)
  : HttpsConfig =
    new HttpsConfig(keyStoreRef, clientKeyStoreRef orElse keyStoreRef, trustStoreRefs)

  def fromConfig(config: Config, configDirectory: Path): HttpsConfig =
    val keyStores = KeyStoreRef.clientAndCommonFromConfig(config, configDirectory).orThrow
    apply(keyStores.common, keyStores.client, TrustStoreRef.fromConfig(config))
