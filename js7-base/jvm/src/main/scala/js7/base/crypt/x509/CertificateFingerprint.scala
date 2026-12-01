package js7.base.crypt.x509

import js7.base.generic.GenericString

/** The SHA-256 fingerprint of a certificate, as 64 lower-case hexadecimal digits.
  *
  * Identifies a certificate, in contrast to its subject's DistinguishedName, which is
  * shared by the old and the new certificate when a certificate is renewed. */
final case class CertificateFingerprint private(string: String)
extends GenericString


object CertificateFingerprint extends GenericString.NonEmpty[CertificateFingerprint]:

  protected def unchecked(string: String): CertificateFingerprint =
    new CertificateFingerprint(string)
