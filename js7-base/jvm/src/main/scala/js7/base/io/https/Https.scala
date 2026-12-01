package js7.base.io.https

import java.io.InputStream
import java.security.KeyStore
import java.security.cert.{Certificate, CertificateFactory, X509Certificate}
import javax.net.ssl.{KeyManager, KeyManagerFactory, SSLContext, SSLEngine, TrustManagerFactory, X509ExtendedKeyManager, X509KeyManager, X509TrustManager}
import js7.base.crypt.x509.X509Cert
import js7.base.data.ByteArray
import js7.base.data.ByteSequence.ops.*
import js7.base.generic.SecretString
import js7.base.io.https.CertificateRole.{Client, Server, Trusted}
import js7.base.log.Logger
import js7.base.utils.AutoClosing.*
import js7.base.utils.ScalaUtils.syntax.*
import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

/**
  * Provides HTTPS keystore and truststore..
  * <p>
  * An alternative to an own keystore might have been via Java system properties:
  * <ul>
  *   <li>Server: javax.net.ssl.keyStore=keystore javax.net.ssl.keyStorePassword=password
  *   <li>Client: javax.net.ssl.trustStore=truststore javax.net.ssl.trustStorePassword=trustword
  * </ul>
  *
  * @author Joacim Zschimmer
  * @see https://docs.oracle.com/javase/8/docs/technotes/guides/security/jsse/JSSERefGuide.html#CreateKeystore
  *      https://doc.akka.io/docs/akka-http/current/server-side/server-https-support.html
  *      https://tools.ietf.org/html/rfc5246
  */
object Https:

  private val logger = Logger[this.type]
  private val PemHeader = ByteArray("-----BEGIN CERTIFICATE-----")
  private val algorithm = KeyManagerFactory.getDefaultAlgorithm  // "SunX509", but for IBM Java: "IbmX509"

  logger.debug(s"algorithm=$algorithm")

  def newServerSSLEngine(
    sslContext: SSLContext,
    httpsClientAuthRequired: Boolean = false)
  : SSLEngine =
    // https://pekko.apache.org/docs/pekko-http/current/server-side/server-https-support.html
    val engine = sslContext.createSSLEngine()
    engine.setUseClientMode(false) // Server mode
    if httpsClientAuthRequired then
      engine.setNeedClientAuth(true)
    engine

  /** The SSLContext for outgoing connections. */
  def loadSSLContext(conf: HttpsConfig): SSLContext =
    load(conf).sslContext

  /** The SSLContexts and the certificates of the key stores and the trust stores.
    *
    * @param sslContext for outgoing connections, with the client key store.
    * @param serverSSLContext for incoming connections, with the server key store.
    *                         The same instance as `sslContext` if both use the same key store.
    * @param certificates the public certificates (no private keys) with their roles. For a key
    *                     store, these are the certificate chains of the private key entries
    *                     (restricted to the alias, if configured), for a trust store the trusted
    *                     certificates. If the client and the server use the same key store, its
    *                     certificates have both roles. */
  final case class Loaded(
    sslContext: SSLContext,
    serverSSLContext: SSLContext,
    certificates: Set[CertificateWithRole])

  def load(conf: HttpsConfig): Loaded =
    val clientKeyStore = conf.clientKeyStoreRef.map(ref => ref -> loadKeyStore(ref, "private"))
    val serverKeyStore = conf.serverKeyStoreRef.map: ref =>
      clientKeyStore.filter(_._1 == ref)  // Load a shared key store only once
        .getOrElse(ref -> loadKeyStore(ref, "private"))
    val trustStores = conf.trustStoreRefs.map(ref => loadKeyStore(ref, "trust"))
    val trustManagers = trustStoresToTrustManagers(trustStores)

    def newSSLContext(keyStore: Option[(KeyStoreRef, KeyStore)]): SSLContext =
      val sslContext = SSLContext.getInstance("TLS")
      sslContext.init(
        keyStore.fold(Array.empty[KeyManager])(keyStoreToKeyManagers),
        Array(CompositeX509TrustManager(trustManagers)),
        null)
      sslContext

    val sslContext = newSSLContext(clientKeyStore)
    val serverSSLContext =
      if serverKeyStore.map(_._1) == clientKeyStore.map(_._1) then
        sslContext
      else
        newSSLContext(serverKeyStore)

    def keyStoreCertificates(role: CertificateRole, keyStore: Option[(KeyStoreRef, KeyStore)]) =
      keyStore.toVector.flatMap: (ref, keyStore) =>
        chainsOfKeyEntries(keyStore, ref.alias).map(CertificateWithRole(_, role))

    val certificates =
      keyStoreCertificates(Server, serverKeyStore) ++
        keyStoreCertificates(Client, clientKeyStore) ++
        trustStores.flatMap: trustStore =>
          trustedCertificates(trustStore).map(CertificateWithRole(_, Trusted))

    Loaded(sslContext, serverSSLContext, certificates.toSet)

  /** The certificate chains (the own certificate first) of the private key entries. */
  private def chainsOfKeyEntries(keyStore: KeyStore, onlyAlias: Option[String])
  : Vector[X509Cert] =
    keyStore.aliases.asScala.toVector
      .filter(alias => onlyAlias.forall(_ == alias) && keyStore.isKeyEntry(alias))
      .flatMap(alias => Option(keyStore.getCertificateChain(alias)).toVector.flatten)
      .collect:
        case cert: X509Certificate => X509Cert(cert)

  private def trustedCertificates(keyStore: KeyStore): Vector[X509Cert] =
    keyStore.aliases.asScala.toVector
      .filter(keyStore.isCertificateEntry)
      .flatMap(alias => Option(keyStore.getCertificate(alias)))
      .collect:
        case cert: X509Certificate => X509Cert(cert)

  private def keyStoreToKeyManagers(ref: KeyStoreRef, keyStore: KeyStore): Array[KeyManager] =
    for a <- ref.alias do if !keyStore.containsAlias(a) then throw new IllegalArgumentException(
      s"Unknown alias=$a for $ref - known aliases: ${keyStore.aliases.asScala.mkString(", ")}")
    val factory = KeyManagerFactory.getInstance(algorithm)
    ref.keyPassword.provideCharArray(
      factory.init(keyStore, _))
    val keyManagers = factory.getKeyManagers

    ref.alias.fold(keyManagers): alias =>
      keyManagers.map:
        case km: X509ExtendedKeyManager =>
          new OneAliasX509ExtendedX509KeyManager(km, alias)

        case km: X509KeyManager =>
          new OneAliasX509KeyManager:
            val keyManager = km
            val alias = alias
        case o => o

  private def trustStoresToTrustManagers(trustStores: Seq[KeyStore]): Seq[X509TrustManager] =
    trustStores.flatMap: trustStore =>
      val factory = TrustManagerFactory.getInstance(algorithm)
      factory.init(trustStore)
      factory.getTrustManagers
    .collect:
      case o: X509TrustManager => Some(o)
      case o =>
        logger.debug(s"Ignoring unknown TrustManager: ${o.getClass.getName} $o")
        None
    .flatten

  private def loadKeyStore(storeRef: StoreRef, kind: String): KeyStore =
    autoClosing(storeRef.url.openStream()):
      loadKeyStoreFromInputStream(_, storeRef.storePassword, storeRef.url.toString, kind)

  private[https] def loadKeyStoreFromInputStream(
    in: InputStream,
    password: SecretString,
    sourcePath: String,
    kind: String)
  : KeyStore =
    val sizeLimit = 10_000_000
    val keyStore: KeyStore =
      try
        val content = ByteArray.fromInputStreamLimited(in, sizeLimit)
          .getOrElse(throw new RuntimeException(
            s"Certificate store must not have more than $sizeLimit bytes: $sourcePath"))
        if content.startsWith(PemHeader) then
          pemToKeyStore(content.toInputStream, name = sourcePathToName(sourcePath))
        else
          pkcs12ToKeyStore(content.toInputStream, password)
      catch case NonFatal(t) =>
        throw new RuntimeException(s"Cannot load keystore '$sourcePath': $t", t)
    log(keyStore, sourcePath, kind)
    keyStore

  private def pkcs12ToKeyStore(in: InputStream, password: SecretString): KeyStore =
    val keyStore = KeyStore.getInstance("PKCS12")
    password.provideCharArray(keyStore.load(in, _))
    keyStore

  private def certificateToString(cert: Certificate): String =
    cert match
      case cert: X509Certificate => X509Cert(cert).toLongString
      case o => o.getType

  private[https] def sourcePathToName(sourcePath: String): String =
    sourcePath.replace('\\', '/').lastIndexOf('/') match
      case -1 => sourcePath
      case i => sourcePath.drop(i + 1)

  private def pemToKeyStore(in: InputStream, name: String): KeyStore =
    val certs = mutable.Buffer.empty[Certificate]
    var eof = false
    while !eof do
      certs += CertificateFactory.getInstance("X.509").generateCertificate(in)
      in.mark(1)
      eof = in.read() < 0
      if !eof then in.reset()
    val keyStore = KeyStore.getInstance(KeyStore.getDefaultType)
    keyStore.load(null, null)
    for (cert, i) <- certs.zipWithIndex do
      keyStore.setCertificateEntry(name + (certs.length > 1) ?? s"#${i + 1}", cert)
    keyStore

  private def log(keyStore: KeyStore, sourcePath: String, kind: String): Unit =
    val iterator = keyStore.aliases.asScala
      .flatMap(a => Option(keyStore.getCertificate(a)).map(a -> _))
    if iterator.isEmpty then
      logger.warn(s"Loaded empty $kind keystore $sourcePath")
    else
      logger.info(s"Loaded $kind keystore $sourcePath" +
        iterator.map:  (alias, cert) =>
          "\n  " +
            (keyStore.isKeyEntry(alias) ?? "Private key ") +
            (keyStore.isCertificateEntry(alias) ?? "Trusted ") +
            certificateToString(cert) +
            " alias=" + alias +
            " (hashCode=" + cert.hashCode + ")"
        .mkString(""))
