package js7.data.server

import fs2.Stream
import io.circe.generic.semiauto.deriveCodec
import js7.base.circeutils.typed.Subtype
import js7.base.crypt.x509.X509Cert
import js7.base.io.https.{CertificateRole, CertificateWithRole}
import js7.base.problem.Checked
import js7.data.item.UnsignedSimpleItemState
import js7.data.server.ServerSettingEvent.{CertificateAdded, CertificateRemoved}
import js7.data.server.ServerSettingState.*

/** The state of a JS7 server.
  *
  * @param certificates The server's TLS certificates (public, no private keys) with their roles.
  */
final case class ServerSettingState(
  item: ServerSetting,
  certificates: Set[CertificateWithRole] = Set.empty)
extends UnsignedSimpleItemState:

  protected type Self = ServerSettingState

  val companion: ServerSettingState.type = ServerSettingState

  def path: ServerSettingPath =
    item.path

  def updateItem(item: ServerSetting): Checked[ServerSettingState] =
    Right(copy(item = item))

  def applyEvent(event: ServerSettingEvent): Checked[ServerSettingState] =
    event match
      case event: CertificateAdded =>
        Right(copy(
          certificates = certificates + event.roleCertificate))

      case CertificateRemoved(role, fingerprint) =>
        // Removing an unknown certificate is ignored
        Right(copy(
          certificates = certificates.filterNot: o =>
            o.role == role && o.fingerprint == fingerprint))

  def estimatedSnapshotSize: Int =
    1 + certificates.size

  override def toSnapshotStream: Stream[fs2.Pure, ServerSetting | CertificateSnapshot] =
    Stream.emit(item) ++
      Stream.iterable(certificates.toVector.sorted).map: o =>
        CertificateSnapshot(path, o.role, o.certificate)

  def recover(snapshot: CertificateSnapshot): ServerSettingState =
    copy(certificates = certificates + CertificateWithRole(snapshot.certificate, snapshot.role))


object ServerSettingState extends UnsignedSimpleItemState.Companion[ServerSettingState]:
  type Key = ServerSettingPath
  type Item = ServerSetting
  override type ItemState = ServerSettingState

  final case class CertificateSnapshot(
    path: ServerSettingPath,
    role: CertificateRole,
    certificate: X509Cert)

  object CertificateSnapshot:
    val subtype: Subtype[CertificateSnapshot] =
      Subtype.named(deriveCodec[CertificateSnapshot], "ServerSettingState.Certificate")
