package js7.data.node

import js7.base.test.OurTestSuite
import js7.data.proxy.ProxyId
import js7.data.subagent.SubagentId

final class Js7ServerIdTest extends OurTestSuite:

  "Controller" in:
    assert(Js7ServerId.primaryController == Js7ServerId.Controller.Primary)
    assert(Js7ServerId.backupController == Js7ServerId.Controller.Backup)

    assert(Js7ServerId.Controller(isBackup = false) == Js7ServerId.Controller.Primary)
    assert(Js7ServerId.Controller(isBackup = true) == Js7ServerId.Controller.Backup)

    assert(Js7ServerId.Controller.Primary.nodeId == NodeId.primary)
    assert(Js7ServerId.Controller.Backup.nodeId == NodeId.backup)

    assert(Js7ServerId.Controller.Primary.toString == "Controller/primary")
    assert(Js7ServerId.Controller.Backup.toString == "Controller/secondary")

  "Controller/primary sorts before Controller/secondary" in:
    assert(Js7ServerId.Controller.Primary.toString < Js7ServerId.Controller.Backup.toString)

  "Subagent" in:
    val subagentId = SubagentId("SUBAGENT")
    val subagent = Js7ServerId.subagent(subagentId)
    assert(subagent == Js7ServerId.Subagent(subagentId))
    assert(subagent == Js7ServerId.Subagent.of(subagentId))
    assert(subagent.toString == "Subagent:SUBAGENT")

  "Proxy" in:
    val proxyId = ProxyId("PROXY")
    assert(Js7ServerId.proxy(proxyId) == Js7ServerId.Proxy(proxyId))
    assert(Js7ServerId.proxy("PROXY") == Js7ServerId.Proxy(proxyId))
    assert(Js7ServerId.proxy(proxyId).toString == "Proxy:PROXY")

  "Provider" in:
    assert(Js7ServerId.Provider.toString == "Provider")

  "Equality" in:
    assert(Js7ServerId.Subagent(SubagentId("A")) != Js7ServerId.Subagent(SubagentId("B")))
    assert(Js7ServerId.Proxy(ProxyId("A")) != Js7ServerId.Proxy(ProxyId("B")))
    assert(Js7ServerId.Controller.Primary != Js7ServerId.Controller.Backup)
    assert(Js7ServerId.Provider != Js7ServerId.Controller.Primary)
    assert(Js7ServerId.Subagent(SubagentId("X")) != Js7ServerId.Proxy(ProxyId("X")))
