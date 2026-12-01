package js7.base.io.https

import js7.base.crypt.x509.{CertificateFingerprint, X509Cert}

/** A public TLS certificate (no private key) with its role.
  *
  * The same certificate may be present in more than one role,
  * for example as server and client certificate. */
final case class CertificateWithRole(certificate: X509Cert, role: CertificateRole):

  def fingerprint: CertificateFingerprint =
    certificate.sha256Fingerprint

  override def toString = s"$role:$certificate"


object CertificateWithRole:

  /** For deterministic output: by role, subject and fingerprint. */
  given Ordering[CertificateWithRole] =
    Ordering.by: o =>
      (o.role, o.certificate.signersDistinguishedName.string, o.fingerprint.string)
