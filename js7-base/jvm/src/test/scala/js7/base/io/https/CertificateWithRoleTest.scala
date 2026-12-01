package js7.base.io.https

import js7.base.crypt.x509.X509Cert
import js7.base.crypt.x509.X509CertTest.generateCertificateFile
import js7.base.io.file.FileUtils.syntax.*
import js7.base.io.file.FileUtils.withTemporaryDirectory
import js7.base.io.https.CertificateRole.{Client, Server, Trusted}
import js7.base.problem.Checked.*
import js7.base.test.OurTestSuite
import js7.base.time.Timestamp

final class CertificateWithRoleTest extends OurTestSuite:

  "fingerprint is the fingerprint of the certificate" in:
    withTemporaryDirectory("CertificateWithRoleTest-"): dir =>
      val cert = loadCert(dir)
      assert(CertificateWithRole(cert, Server).fingerprint == cert.sha256Fingerprint)

  "Ordering is by role" in:
    withTemporaryDirectory("CertificateWithRoleTest-"): dir =>
      val cert = loadCert(dir)
      val sorted = Seq(CertificateWithRole(cert, Trusted), CertificateWithRole(cert, Client),
        CertificateWithRole(cert, Server)).sorted
      assert(sorted.map(_.role) == Seq(Server, Client, Trusted))

  private def loadCert(dir: java.nio.file.Path): X509Cert =
    X509Cert.fromPem(generateCertificateFile(dir).contentString, Some(Timestamp.now)).orThrow
