package js7.common.pekkohttp.web

import java.nio.file.Files.{getLastModifiedTime, setLastModifiedTime}
import java.nio.file.StandardCopyOption.REPLACE_EXISTING
import js7.base.generic.SecretString
import js7.base.io.JavaResource
import js7.base.io.file.FileUtils.syntax.*
import js7.base.io.file.FileUtils.withTemporaryDirectory
import js7.base.io.https.CertificateRole.{Client, Server, Trusted}
import js7.base.io.https.{HttpsConfig, KeyStoreRef, CertificateWithRole, SSLContextProvider, TrustStoreRef}
import js7.base.test.OurTestSuite
import js7.data.server.ServerTestData.{otherCert, otherCertPem, testCert, testCertPem}

final class SSLContextProviderTest extends OurTestSuite:

  private val changedTrustStore = JavaResource(getClass.getClassLoader,
    "js7/common/pekkohttp/https/test2-resources/export/https-truststore.p12")

  "No stores" in:
    assert(SSLContextProvider.empty.sslContext.isEmpty)
    assert(SSLContextProvider.static(HttpsConfig.empty).sslContext.isEmpty)
    assert(SSLContextProvider.dynamic(HttpsConfig.empty).sslContext.isEmpty)

  "certificates" in:
    assert(SSLContextProvider.empty.certificates.isEmpty)
    withTemporaryDirectory("SSLContextProviderTest-"): directory =>
      val file = directory / "truststore.pem"
      file := testCertPem
      val httpsConfig = HttpsConfig(trustStoreRefs = Seq(TrustStoreRef(file, SecretString(""))))
      val expected = Set(CertificateWithRole(testCert, Trusted))
      assert(SSLContextProvider.static(httpsConfig).certificates == expected)
      val dynamic = SSLContextProvider.dynamic(httpsConfig)
      assert(dynamic.certificates == expected)

      file := otherCertPem
      setLastModifiedTime(file, java.nio.file.attribute.FileTime.fromMillis(
        getLastModifiedTime(file).toMillis + 5000))
      assert(dynamic.certificates == Set(CertificateWithRole(otherCert, Trusted)))

  "serverSSLContext" - {
    val keyStore = PekkoWebServerTest.KeyStoreResource
    val otherKeyStore = JavaResource(getClass.getClassLoader,
      "js7/common/pekkohttp/https/test2-resources/private/https-keystore.p12")

    def ref(file: java.nio.file.Path) =
      KeyStoreRef(file, None, SecretString("jobscheduler"), SecretString("jobscheduler"))

    "No stores" in:
      assert(SSLContextProvider.empty.serverSSLContext.isEmpty)
      assert(SSLContextProvider.static(HttpsConfig.empty).serverSSLContext.isEmpty)
      assert(SSLContextProvider.dynamic(HttpsConfig.empty).serverSSLContext.isEmpty)

    "The same key store for server and client: the same SSLContext" in:
      withTemporaryDirectory("SSLContextProviderTest-"): directory =>
        val file = directory / "keystore.p12"
        keyStore.copyToFile(file)
        for provider <- Seq(
          SSLContextProvider.static(HttpsConfig(keyStoreRef = Some(ref(file)))),
          SSLContextProvider.dynamic(HttpsConfig(keyStoreRef = Some(ref(file)))))
        do
          assert(provider.sslContext.get eq provider.serverSSLContext.get)

    "Different key stores for server and client: different SSLContexts" in:
      withTemporaryDirectory("SSLContextProviderTest-"): directory =>
        val serverFile = directory / "server.p12"
        val clientFile = directory / "client.p12"
        keyStore.copyToFile(serverFile)
        otherKeyStore.copyToFile(clientFile)
        val httpsConfig = HttpsConfig(
          keyStoreRef = Some(ref(serverFile)),
          clientKeyStoreRef = Some(ref(clientFile)))
        for provider <- Seq(
          SSLContextProvider.static(httpsConfig),
          SSLContextProvider.dynamic(httpsConfig))
        do
          assert(provider.sslContext.get ne provider.serverSSLContext.get)
          assert(provider.certificates.map(_.role) == Set(Server, Client))

    "dynamic rereads when the server key store has changed" in:
      withTemporaryDirectory("SSLContextProviderTest-"): directory =>
        val serverFile = directory / "server.p12"
        val clientFile = directory / "client.p12"
        keyStore.copyToFile(serverFile)
        otherKeyStore.copyToFile(clientFile)
        val dynamic = SSLContextProvider.dynamic(HttpsConfig(
          keyStoreRef = Some(ref(serverFile)),
          clientKeyStoreRef = Some(ref(clientFile))))
        val server1 = dynamic.serverSSLContext.get
        val client1 = dynamic.sslContext.get
        assert(dynamic.serverSSLContext.get eq server1)

        // Only the server key store changes
        otherKeyStore.copyToFile(serverFile, REPLACE_EXISTING)
        setLastModifiedTime(serverFile, java.nio.file.attribute.FileTime.fromMillis(
          getLastModifiedTime(serverFile).toMillis + 5000))
        assert(dynamic.serverSSLContext.get ne server1)
        // Both contexts are replaced together, the provider has loaded all stores anew
        assert(dynamic.sslContext.get ne client1)
  }

  "static reads once, dynamic rereads when a file has changed" in:
    withTemporaryDirectory("SSLContextProviderTest-"): directory =>
      val file = directory / "truststore.p12"
      PekkoWebServerTest.TrustStoreResource.copyToFile(file)
      val httpsConfig = HttpsConfig(
        trustStoreRefs = Seq(TrustStoreRef(file, SecretString("jobscheduler"))))
      val static = SSLContextProvider.static(httpsConfig)
      val dynamic = SSLContextProvider.dynamic(httpsConfig)
      val static1 = static.sslContext.get
      val dynamic1 = dynamic.sslContext.get
      assert(static.sslContext.get eq static1)
      assert(dynamic.sslContext.get eq dynamic1) // Unchanged file, same instance

      changedTrustStore.copyToFile(file, REPLACE_EXISTING)
      setLastModifiedTime(file, java.nio.file.attribute.FileTime.fromMillis(
        getLastModifiedTime(file).toMillis + 5000))
      assert(static.sslContext.get eq static1)
      val dynamic2 = dynamic.sslContext.get
      assert(dynamic2 ne dynamic1)
      assert(dynamic.sslContext.get eq dynamic2)

  "memoized returns the same value while the SSLContext is unchanged" in:
    withTemporaryDirectory("SSLContextProviderTest-"): directory =>
      val file = directory / "truststore.p12"
      PekkoWebServerTest.TrustStoreResource.copyToFile(file)
      val httpsConfig = HttpsConfig(
        trustStoreRefs = Seq(TrustStoreRef(file, SecretString("jobscheduler"))))
      val dynamic = SSLContextProvider.dynamic(httpsConfig)
      val key = SSLContextProvider.MemoKey[AnyRef]
      val key2 = SSLContextProvider.MemoKey[AnyRef]
      var builds = 0
      def build(sslContext: javax.net.ssl.SSLContext): AnyRef =
        builds += 1
        new Object

      val value1 = dynamic.memoized(key)(build).get
      assert(dynamic.memoized(key)(build).get eq value1)
      assert(builds == 1) // Not built again

      val other = dynamic.memoized(key2)(build).get
      assert(other ne value1) // Other key has its own value
      assert(builds == 2)

      changedTrustStore.copyToFile(file, REPLACE_EXISTING)
      setLastModifiedTime(file, java.nio.file.attribute.FileTime.fromMillis(
        getLastModifiedTime(file).toMillis + 5000))
      val value2 = dynamic.memoized(key)(build).get
      assert(value2 ne value1) // Built again for the changed SSLContext
      assert(builds == 3)

      assert(SSLContextProvider.empty.memoized(key)(build).isEmpty)
