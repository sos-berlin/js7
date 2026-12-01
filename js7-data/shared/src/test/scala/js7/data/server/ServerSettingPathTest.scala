package js7.data.server

import js7.base.circeutils.CirceUtils.JsonStringInterpolator
import js7.base.test.OurTestSuite
import js7.data.controller.ControllerState
import js7.data.item.UnsignedSimpleItemPath
import js7.data.node.Js7ServerId
import js7.data.subagent.SubagentId
import js7.tester.CirceJsonTester.testJson

final class ServerSettingPathTest extends OurTestSuite:

  "string is the Js7ServerId's toString" in:
    def check(serverId: Js7ServerId.EngineServerId, string: String) =
      val path = ServerSettingPath(serverId)
      assert(path.string == string)
      assert(ServerSettingPath.checked(string) == Right(path))

    check(Js7ServerId.Controller.Primary, "Controller/primary")
    check(Js7ServerId.Controller.Backup, "Controller/secondary")
    check(Js7ServerId.Subagent(SubagentId("SUBAGENT")), "Subagent:SUBAGENT")

  "A SubagentId named Provider or Controller is a subagent" in:
    assert(ServerSettingPath.checked("Subagent:Provider") ==
      Right(ServerSettingPath.subagent(SubagentId("Provider"))))
    assert(ServerSettingPath.checked("Subagent:Controller") ==
      Right(ServerSettingPath.subagent(SubagentId("Controller"))))

  "Invalid" in:
    assert(ServerSettingPath.checked("").isLeft)
    assert(ServerSettingPath.checked("Controller").isLeft)
    assert(ServerSettingPath.checked("Controller/Primary").isLeft)
    assert(ServerSettingPath.checked("Controller/Other").isLeft)
    assert(ServerSettingPath.checked("SUBAGENT").isLeft)
    assert(ServerSettingPath.checked("Subagent:").isLeft)
    assert(ServerSettingPath.checked("Proxy:PROXY").isLeft)
    assert(ServerSettingPath.checked("Provider").isLeft)

  "JSON" in:
    given io.circe.Codec[UnsignedSimpleItemPath] =
      UnsignedSimpleItemPath.jsonCodec(Seq(ServerSettingPath))
    testJson[UnsignedSimpleItemPath](
      ServerSettingPath.subagent(SubagentId("SUBAGENT")),
      json""" "ServerSetting:Subagent:SUBAGENT" """)

  "ServerSetting JSON" in:
    import ControllerState.inventoryItemJsonCodec
    testJson[js7.data.item.InventoryItem](
      ServerSetting.initial(ServerSettingPath.primaryController),
      json"""{
        "TYPE": "ServerSetting",
        "path": "Controller/primary",
        "itemRevision": 0
      }""")
