package js7.data.server

import js7.base.io.https.CertificateRole.{Client, Server, Trusted}
import js7.base.io.https.CertificateWithRole
import js7.base.problem.Checked.Ops
import js7.base.test.OurTestSuite
import js7.base.web.Uri
import js7.data.agent.AgentPath
import js7.data.controller.ControllerState
import js7.data.event.KeyedEvent.NoKey
import js7.data.item.ItemRevision
import js7.data.item.UnsignedSimpleItemEvent.UnsignedSimpleItemAdded
import js7.data.server.ServerSettingEvent.{CertificateAdded, CertificateRemoved}
import js7.data.server.ServerTestData.{otherCert, renewedCert, testCert}
import js7.data.subagent.SubagentItemStateEvent.{SubagentReset, SubagentRestarted, SubagentShutdown, SubagentShutdownStarted}
import js7.data.subagent.{SubagentId, SubagentItem}

final class ServerSettingStateTest extends OurTestSuite:

  private val path = ServerSettingPath.primaryController
  private val initial = ServerSetting.initial(path).toInitialItemState

  "applyEvent" in:
    var state = initial
    state = state.applyEvent(CertificateAdded(Server, testCert)).orThrow
    state = state.applyEvent(CertificateAdded(Client, testCert)).orThrow
    state = state.applyEvent(CertificateAdded(Trusted, otherCert)).orThrow
    assert(state.certificates == Set(
      CertificateWithRole(testCert, Server),
      CertificateWithRole(testCert, Client),
      CertificateWithRole(otherCert, Trusted)))

    // Adding an existing certificate in the same role changes nothing
    assert(state.applyEvent(CertificateAdded(Server, testCert)) == Right(state))

    // Removes the certificate only from the role
    state = state.applyEvent(CertificateRemoved(Server, testCert.sha256Fingerprint)).orThrow
    assert(state.certificates == Set(
      CertificateWithRole(testCert, Client),
      CertificateWithRole(otherCert, Trusted)))

    // Unknown certificate is ignored
    assert(state.applyEvent(CertificateRemoved(Server, testCert.sha256Fingerprint)) == Right(state))

  "Certificates with the same subject are different certificates" in:
    // The renewed certificate has the same subject as the old one
    val state = initial
      .applyEvent(CertificateAdded(Trusted, testCert)).orThrow
      .applyEvent(CertificateAdded(Trusted, renewedCert)).orThrow
    assert(state.certificates.size == 2)

    val removed = state.applyEvent(CertificateRemoved(Trusted, testCert.sha256Fingerprint)).orThrow
    assert(removed.certificates == Set(CertificateWithRole(renewedCert, Trusted)))

  "snapshot" in:
    val state = initial
      .applyEvent(CertificateAdded(Server, testCert)).orThrow
      .applyEvent(CertificateAdded(Client, testCert)).orThrow
      .applyEvent(CertificateAdded(Trusted, otherCert)).orThrow
    val snapshots = state.toSnapshotStream.toList
    assert(snapshots.head == state.item)
    val certificateSnapshots = snapshots.tail.collect:
      case o: ServerSettingState.CertificateSnapshot => o
    assert(certificateSnapshots.size == 3)
    assert(certificateSnapshots.map(_.role) == Seq(Server, Client, Trusted)) // sorted
    assert(certificateSnapshots.foldLeft(initial)(_.recover(_)) == state)

  "ControllerState" - {
    lazy val controllerState = ControllerState.emptyForTest
      .applyKeyedEvent(NoKey <-: UnsignedSimpleItemAdded(ServerSetting.initial(path)))
      .orThrow
      .applyKeyedEvent(path <-: CertificateAdded(Server, testCert))
      .orThrow

    "ServerSettingEvent" in:
      assert(controllerState.keyTo(ServerSettingState)(path).certificates ==
        Set(CertificateWithRole(testCert, Server)))

    "Snapshot and recovery" in:
      assert(controllerState.toRecovered(ControllerState.EmptyVolatile) == controllerState)

    "toServerSettingEvents" - {
      "ServerSetting exists" in:
        assert(controllerState.toServerSettingEvents(path, CertificateAdded(Trusted, otherCert) :: Nil) ==
          Vector(path <-: CertificateAdded(Trusted, otherCert)))

      "Missing ServerSetting of a Controller is added, once" in:
        val backup = ServerSettingPath.backupController
        assert(controllerState.toServerSettingEvents(backup,
          Seq(CertificateAdded(Server, testCert), CertificateAdded(Trusted, otherCert))
        ) == Vector(
          NoKey <-: UnsignedSimpleItemAdded(ServerSetting.initial(backup)),
          backup <-: CertificateAdded(Server, testCert),
          backup <-: CertificateAdded(Trusted, otherCert)))

      "No events, no ServerSetting" in:
        assert(controllerState.toServerSettingEvents(ServerSettingPath.backupController, Nil)
          .isEmpty)

      "Events for unknown Subagent are ignored" in:
        val unknown = ServerSettingPath.subagent(SubagentId("UNKNOWN"))
        assert(controllerState.toServerSettingEvents(unknown, CertificateAdded(Trusted, otherCert) :: Nil)
          .isEmpty)
    }

    "SubagentRestarted and SubagentReset clear the Subagent's certificates" in:
      val agentPath = AgentPath("AGENT")
      val subagentId = SubagentId("SUBAGENT")
      val subagentPath = ServerSettingPath.subagent(subagentId)
      val controllerPath = ServerSettingPath.primaryController
      val withSubagent = controllerState
        .applyKeyedEvent(NoKey <-: UnsignedSimpleItemAdded(
          SubagentItem(subagentId, agentPath, Uri("https://example.com"),
            itemRevision = Some(ItemRevision(0)))))
        .orThrow
        .applyKeyedEvent(NoKey <-: UnsignedSimpleItemAdded(ServerSetting.initial(subagentPath)))
        .orThrow
        .applyKeyedEvent(subagentPath <-: CertificateAdded(Server, otherCert))
        .orThrow
      def certificates(state: ControllerState, path: ServerSettingPath) =
        state.keyTo(ServerSettingState)(path).certificates

      assert(certificates(withSubagent, subagentPath) == Set(CertificateWithRole(otherCert, Server)))
      for event <- Seq(SubagentRestarted, SubagentReset) do
        val state = withSubagent.applyKeyedEvent(subagentId <-: event).orThrow
        assert(certificates(state, subagentPath).isEmpty)
        // Other servers are not touched
        assert(certificates(state, controllerPath) == Set(CertificateWithRole(testCert, Server)))
        // The new process journals its certificates anew
        assert(certificates(state.applyKeyedEvent(subagentPath <-: CertificateAdded(Server, otherCert)).orThrow,
          subagentPath) == Set(CertificateWithRole(otherCert, Server)))

      // Other events do not clear
      for event <- Seq(SubagentShutdownStarted, SubagentShutdown) do
        assert(certificates(withSubagent.applyKeyedEvent(subagentId <-: event).orThrow, subagentPath)
          .nonEmpty)

    "isServerSettingOfAgent" in:
      val agentPath = AgentPath("AGENT")
      val subagentId = SubagentId("SUBAGENT")
      val state = controllerState
        .applyKeyedEvent(NoKey <-: UnsignedSimpleItemAdded(
          SubagentItem(subagentId, agentPath, Uri("https://example.com"),
            itemRevision = Some(ItemRevision(0)))))
        .orThrow
      val subagentPath = ServerSettingPath.subagent(subagentId)
      assert(state.isServerSettingOfAgent(subagentPath, agentPath))
      // A Subagent of another Agent
      assert(!state.isServerSettingOfAgent(subagentPath, AgentPath("OTHER")))
      // An Agent must not change a Controller's certificates
      assert(!state.isServerSettingOfAgent(ServerSettingPath.primaryController, agentPath))
      assert(!state.isServerSettingOfAgent(ServerSettingPath.backupController, agentPath))
      // Events for an unknown Subagent are dropped later by toServerSettingEvents
      assert(state.isServerSettingOfAgent(
        ServerSettingPath.subagent(SubagentId("UNKNOWN")), agentPath))
  }
