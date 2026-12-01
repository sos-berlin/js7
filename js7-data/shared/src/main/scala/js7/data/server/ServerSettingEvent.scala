package js7.data.server

import io.circe.generic.semiauto.deriveCodec
import js7.base.circeutils.typed.{Subtype, TypedJsonCodec}
import js7.base.crypt.x509.{CertificateFingerprint, X509Cert}
import js7.base.io.https.{CertificateRole, CertificateWithRole}
import js7.data.event.Event

/** An event of a JS7 server, keyed by the ServerSettingPath (Js7ServerId). */
sealed trait ServerSettingEvent extends Event.IsKeyBase[ServerSettingEvent]:

  type Key = ServerSettingEvent.Key
  def keyCompanion: ServerSettingEvent.type = ServerSettingEvent


object ServerSettingEvent extends Event.CompanionForKey[ServerSettingPath, ServerSettingEvent]:

  given implicitSelf: ServerSettingEvent.type = this

  sealed trait CertificateEvent extends ServerSettingEvent

  object CertificateEvent:
    given TypedJsonCodec[CertificateEvent] = TypedJsonCodec(
      Subtype(deriveCodec[CertificateAdded]),
      Subtype(deriveCodec[CertificateRemoved]))

  /** A TLS certificate of the server has been added in the role.
    *
    * The same certificate may have several roles (for example as server and client certificate),
    * then there is one event for each role. */
  final case class CertificateAdded(role: CertificateRole, certificate: X509Cert)
  extends CertificateEvent:

    def roleCertificate: CertificateWithRole =
      CertificateWithRole(certificate, role)

    override def toString = s"CertificateAdded($role, $certificate)"


  /** A TLS certificate of the server has been removed from the role.
    * The certificate is identified by its fingerprint, because its subject's DistinguishedName
    * is the same as of a renewed certificate. */
  final case class CertificateRemoved(role: CertificateRole, fingerprint: CertificateFingerprint)
  extends CertificateEvent


  /** The events which change the `known` certificates into the `current` ones.
    *
    * Removals come first. The order is deterministic.
    * The events are idempotent, so they may be applied again without harm. */
  def certificateEvents(known: Set[CertificateWithRole], current: Set[CertificateWithRole])
  : Vector[CertificateEvent] =
    val removed = (known -- current).toVector.sorted.map: o =>
      CertificateRemoved(o.role, o.fingerprint)
    val added = (current -- known).toVector.sorted.map: o =>
      CertificateAdded(o.role, o.certificate)
    removed ++ added

  given TypedJsonCodec[ServerSettingEvent] = TypedJsonCodec(
    Subtype[CertificateEvent])
