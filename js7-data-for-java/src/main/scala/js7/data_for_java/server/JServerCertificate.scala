package js7.data_for_java.server

import java.security.cert.X509Certificate
import js7.base.io.https.CertificateRole
import js7.data.node.Js7ServerId

/** A public TLS certificate of a Controller node or a Subagent, with its role.
  *
  * @param certificate the certificate, for example for `getNotAfter()` and
  *                    `getSubjectX500Principal()`. It has no private key.
  * @param role how the certificate is used: as server certificate (presented to clients),
  *             as client certificate (presented to servers), or as trusted certificate.
  * @param serverId the Controller node or Subagent which uses the certificate. */
final case class JServerCertificate(
  certificate: X509Certificate,
  role: CertificateRole,
  serverId: Js7ServerId)
