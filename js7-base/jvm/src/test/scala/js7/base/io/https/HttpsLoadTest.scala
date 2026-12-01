package js7.base.io.https

import java.nio.file.Path
import java.security.cert.{CertificateFactory, X509Certificate}
import js7.base.crypt.x509.Openssl.openssl
import js7.base.crypt.x509.X509Cert
import js7.base.generic.SecretString
import js7.base.io.file.FileUtils.syntax.*
import js7.base.io.file.FileUtils.withTemporaryDirectory
import js7.base.io.https.CertificateRole.{Client, Server, Trusted}
import js7.base.test.OurTestSuite
import scala.sys.process.*
import scala.jdk.CollectionConverters.*

/** Tests `Https.load`, which loads the SSLContexts and the certificates with their roles. */
final class HttpsLoadTest extends OurTestSuite:

  private val password = "TEST-PASSWORD"

  "Server and client key store differ" in:
    withTemporaryDirectory("HttpsLoadTest-"): dir =>
      val server = makeKeyStore(dir, "server", "/CN=server")
      val client = makeKeyStore(dir, "client", "/CN=client")
      val trusted = makeTrustFile(dir, "trusted", "/CN=trusted")
      val loaded = Https.load(HttpsConfig(
        keyStoreRef = Some(keyStoreRef(server)),
        clientKeyStoreRef = Some(keyStoreRef(client)),
        trustStoreRefs = Seq(TrustStoreRef(trusted.file, SecretString("")))))

      assert(loaded.certificates == Set(
        CertificateWithRole(server.certificate, Server),
        CertificateWithRole(client.certificate, Client),
        CertificateWithRole(trusted.certificate, Trusted)))
      assert(loaded.sslContext ne loaded.serverSSLContext)

  "Without a separate client key store, the server's certificate is the client's, too" in:
    withTemporaryDirectory("HttpsLoadTest-"): dir =>
      val server = makeKeyStore(dir, "server", "/CN=server")
      val trusted = makeTrustFile(dir, "trusted", "/CN=trusted")
      val loaded = Https.load(HttpsConfig(
        keyStoreRef = Some(keyStoreRef(server)),
        trustStoreRefs = Seq(TrustStoreRef(trusted.file, SecretString("")))))

      assert(loaded.certificates == Set(
        CertificateWithRole(server.certificate, Server),
        CertificateWithRole(server.certificate, Client),
        CertificateWithRole(trusted.certificate, Trusted)))
      assert(loaded.sslContext eq loaded.serverSSLContext)

  "Only clientKeyStoreRef: no server certificate" in:
    withTemporaryDirectory("HttpsLoadTest-"): dir =>
      val key = makeKeyStore(dir, "key", "/CN=key")
      val loaded = Https.load(HttpsConfig(clientKeyStoreRef = Some(keyStoreRef(key))))
      assert(loaded.certificates == Set(CertificateWithRole(key.certificate, Client)))
      assert(loaded.sslContext ne loaded.serverSSLContext)

  "Only serverKeyStoreRef: used for server and client, too" in:
    withTemporaryDirectory("HttpsLoadTest-"): dir =>
      val server = makeKeyStore(dir, "server", "/CN=server")
      val loaded = Https.load(HttpsConfig(keyStoreRef = Some(keyStoreRef(server))))
      assert(loaded.certificates == Set(
        CertificateWithRole(server.certificate, Server),
        CertificateWithRole(server.certificate, Client)))
      assert(loaded.sslContext eq loaded.serverSSLContext)

  "Only trust stores" in:
    withTemporaryDirectory("HttpsLoadTest-"): dir =>
      val trusted = makeTrustFile(dir, "trusted", "/CN=trusted")
      val loaded = Https.load(HttpsConfig(
        trustStoreRefs = Seq(TrustStoreRef(trusted.file, SecretString("")))))
      assert(loaded.certificates == Set(CertificateWithRole(trusted.certificate, Trusted)))

  "The certificate chain of a key entry has the role, too" in:
    withTemporaryDirectory("HttpsLoadTest-"): dir =>
      val ca = makeCa(dir, "ca", "/CN=ca")
      val leaf = makeKeyStoreSignedBy(dir, ca, "leaf", "/CN=leaf")
      val loaded = Https.load(HttpsConfig(keyStoreRef = Some(keyStoreRef(leaf))))
      assert(leaf.chain.size == 2) // The key store contains the leaf and the CA certificate
      assert(loaded.certificates.filter(_.role == Server) == Set(
        CertificateWithRole(leaf.certificate, Server),
        CertificateWithRole(ca.certificate, Server)))

  "Only the key entry of the alias is returned" in:
    withTemporaryDirectory("HttpsLoadTest-"): dir =>
      val a = makeKeyStore(dir, "a", "/CN=a")
      val b = makeKeyStore(dir, "b", "/CN=b")
      val twoKeys = dir / "two.p12"
      // Merge the two key stores into one with two key entries
      run(s"keytool -importkeystore -srckeystore ${a.file} -srcstoretype PKCS12 " +
        s"-srcstorepass $password -destkeystore $twoKeys -deststoretype PKCS12 " +
        s"-deststorepass $password -noprompt")
      run(s"keytool -importkeystore -srckeystore ${b.file} -srcstoretype PKCS12 " +
        s"-srcstorepass $password -destkeystore $twoKeys -deststoretype PKCS12 " +
        s"-deststorepass $password -noprompt")
      def load(alias: Option[String]) = Https.load(HttpsConfig(
        keyStoreRef = Some(KeyStoreRef(twoKeys, alias, SecretString(password), SecretString(password)))))
      assert(load(None).certificates.filter(_.role == Server) == Set(
        CertificateWithRole(a.certificate, Server),
        CertificateWithRole(b.certificate, Server)))
      assert(load(Some("a")).certificates.filter(_.role == Server) == Set(CertificateWithRole(a.certificate, Server)))
      assert(load(Some("b")).certificates.filter(_.role == Server) == Set(CertificateWithRole(b.certificate, Server)))

  "HttpsConfig" - {
    val ref = KeyStoreRef(Path.of("/a.p12"), None, SecretString(""), SecretString(""))
    val serverRef = KeyStoreRef(Path.of("/server.p12"), None, SecretString(""), SecretString(""))
    val trustRef = TrustStoreRef(Path.of("/trust.p12"), SecretString(""))

    "isEmpty" in:
      assert(HttpsConfig.empty.isEmpty)
      assert(!HttpsConfig(keyStoreRef = Some(serverRef)).isEmpty)
      assert(!HttpsConfig(clientKeyStoreRef = Some(ref)).isEmpty)
      assert(!HttpsConfig(trustStoreRefs = Seq(trustRef)).isEmpty)

    "clientKeyStoreRef" in:
      assert(HttpsConfig(keyStoreRef = Some(serverRef)).clientKeyStoreRef == Some(serverRef))
      assert(HttpsConfig(Some(serverRef), Some(ref)).clientKeyStoreRef == Some(ref))
      assert(HttpsConfig(clientKeyStoreRef = Some(ref)).clientKeyStoreRef == Some(ref))
      assert(HttpsConfig.empty.clientKeyStoreRef.isEmpty)

    "storeRefs and files contain each store only once" in:
      assert(HttpsConfig(Some(ref), Some(ref), Seq(trustRef)).storeRefs == Vector(ref, trustRef))
      assert(HttpsConfig(Some(serverRef), Some(ref), Seq(trustRef)).files ==
        Vector(Path.of("/a.p12"), Path.of("/server.p12"), Path.of("/trust.p12")))

    "fromConfig" in:
      def conf(hocon: String) =
        HttpsConfig.fromConfig(
          com.typesafe.config.ConfigFactory.parseString(hocon), Path.of("/config"))
      val keystore = "js7.web.https.keystore { file = /server.p12, store-password = a, key-password = a }\n"
      val clientKeystore = "js7.web.https.client-keystore { file = /client.p12, store-password = a, key-password = a }\n"

      assert(conf("").isEmpty)
      // Only the keystore: used for server and client
      val onlyServer = conf(keystore)
      assert(onlyServer.serverKeyStoreRef.map(_.url.getPath) == Some("/server.p12"))
      assert(onlyServer.clientKeyStoreRef == onlyServer.serverKeyStoreRef)
      // Both
      val both = conf(keystore + clientKeystore)
      assert(both.serverKeyStoreRef.map(_.url.getPath) == Some("/server.p12"))
      assert(both.clientKeyStoreRef.map(_.url.getPath) == Some("/client.p12"))
      // Only the client-keystore: no server key store
      val onlyClient = conf(clientKeystore)
      assert(onlyClient.serverKeyStoreRef.isEmpty)
      assert(onlyClient.clientKeyStoreRef.map(_.url.getPath) == Some("/client.p12"))
  }

  //----------------------------------------------------------------------------

  private final case class Made(file: Path, chain: Vector[X509Certificate]):
    def certificate: X509Cert = X509Cert(chain.head)

  private def keyStoreRef(made: Made) =
    KeyStoreRef(made.file, None, SecretString(password), SecretString(password))

  /** The key entry's alias is `name`. */
  private def makeKeyStore(dir: Path, name: String, subject: String): Made =
    val crt = dir / s"$name.crt"
    val key = dir / s"$name.key"
    val p12 = dir / s"$name.p12"
    run(s"$openssl req -batch -x509 -newkey rsa:2048 -days 1 -nodes -subj $subject " +
      s"-out $crt -keyout $key")
    run(s"$openssl pkcs12 -export -in $crt -inkey $key -out $p12 -passout pass:$password " +
      s"-name $name")
    Made(p12, Vector(readCertificate(crt)))

  private def makeTrustFile(dir: Path, name: String, subject: String): Made =
    val crt = dir / s"$name.pem"
    run(s"$openssl req -batch -x509 -newkey rsa:2048 -days 1 -nodes -subj $subject " +
      s"-out $crt -keyout ${dir / s"$name.key"}")
    Made(crt, Vector(readCertificate(crt)))

  private final case class Ca(crt: Path, key: Path, certificate: X509Cert)

  private def makeCa(dir: Path, name: String, subject: String): Ca =
    val crt = dir / s"$name.crt"
    val key = dir / s"$name.key"
    run(s"$openssl req -batch -x509 -newkey rsa:2048 -days 1 -nodes -subj $subject " +
      s"-out $crt -keyout $key")
    Ca(crt, key, X509Cert(readCertificate(crt)))

  private def makeKeyStoreSignedBy(dir: Path, ca: Ca, name: String, subject: String): Made =
    val key = dir / s"$name.key"
    val csr = dir / s"$name.csr"
    val crt = dir / s"$name.crt"
    val p12 = dir / s"$name.p12"
    run(s"$openssl req -batch -new -newkey rsa:2048 -nodes -subj $subject -keyout $key -out $csr")
    run(s"$openssl x509 -req -in $csr -CA ${ca.crt} -CAkey ${ca.key} -CAcreateserial -days 1 " +
      s"-out $crt")
    run(s"$openssl pkcs12 -export -in $crt -inkey $key -certfile ${ca.crt} -out $p12 " +
      s"-passout pass:$password -name $name")
    Made(p12, Vector(readCertificate(crt), ca.certificate.x509Certificate))

  private def readCertificate(file: Path): X509Certificate =
    CertificateFactory.getInstance("X.509")
      .generateCertificates(java.io.FileInputStream(file.toFile)).asScala
      .collect { case o: X509Certificate => o }.head

  private def run(command: String): Unit =
    val output = StringBuilder()
    val rc = command.!(ProcessLogger(line => output.append(line).append('\n')))
    assert(rc == 0, s"$command\n$output")
