package js7.data.subagent

import io.circe.generic.semiauto.deriveCodec
import js7.base.circeutils.typed.{Subtype, TypedJsonCodec}
import js7.base.crypt.x509.{CertificateFingerprint, X509Cert}
import js7.base.io.https.CertificateRole
import js7.base.utils.IntelliJUtils.intelliJuseImport
import js7.data.event.NoKeyEvent
import js7.data.item.InventoryItem
import js7.data.subagent.SubagentState.inventoryItemJsonCodec

trait SubagentEvent extends NoKeyEvent


object SubagentEvent :
  final case class SubagentItemAttached(item: InventoryItem)
  extends SubagentEvent:
    override def toShortString = s"$SubagentItemAttached(${item.key})"


  type SubagentShutdownStarted = SubagentShutdownStarted.type
  case object SubagentShutdownStarted
  extends SubagentEvent

  type SubagentShutdown = SubagentShutdown.type
  case object SubagentShutdown
  extends SubagentEvent

  /** A TLS certificate of the Subagent has been added in the role.
    *
    * The Subagent does not know its SubagentId before being dedicated.
    * So the Director translates this event to a CertificateAdded with the Subagent's Js7ServerId. */
  final case class SubagentCertificateAdded(role: CertificateRole, certificate: X509Cert)
  extends SubagentEvent:
    override def toString = s"SubagentCertificateAdded($role, $certificate)"

  /** A TLS certificate of the Subagent has been removed from the role.
    *
    * The Director translates this event to a CertificateRemoved with the Subagent's Js7ServerId. */
  final case class SubagentCertificateRemoved(
    role: CertificateRole,
    fingerprint: CertificateFingerprint)
  extends SubagentEvent

  implicit val jsonCodec: TypedJsonCodec[SubagentEvent] = TypedJsonCodec(
    Subtype(deriveCodec[SubagentItemAttached]),
    Subtype(SubagentShutdownStarted),
    Subtype(SubagentShutdown),
    Subtype(deriveCodec[SubagentCertificateAdded]),
    Subtype(deriveCodec[SubagentCertificateRemoved]))

  intelliJuseImport(inventoryItemJsonCodec)
