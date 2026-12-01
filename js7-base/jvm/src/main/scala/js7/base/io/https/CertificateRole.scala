package js7.base.io.https

import io.circe.{Codec, Decoder, Encoder}

/** How a TLS certificate is used.
  *
  * A Java enum, to be usable by Java code (`CertificateRole.Server`, `values()`). */
enum CertificateRole extends java.lang.Enum[CertificateRole]:
  /** The server's own certificate, presented to clients (`js7.web.https.keystore`). */
  case Server

  /** The own certificate for outgoing connections, presented to servers
    * (`js7.web.https.client-keystore`, if not configured: the server's certificate). */
  case Client

  /** A certificate of a trust store (`js7.web.https.truststores`), trusted for outgoing and
    * for incoming connections. */
  case Trusted


object CertificateRole:

  given Ordering[CertificateRole] = Ordering.by(_.ordinal)

  given Codec[CertificateRole] =
    Codec.from(
      Decoder.decodeString.emap: string =>
        values.find(_.name == string).toRight(s"Unknown CertificateRole: $string"),
      Encoder.encodeString.contramap(_.name))
