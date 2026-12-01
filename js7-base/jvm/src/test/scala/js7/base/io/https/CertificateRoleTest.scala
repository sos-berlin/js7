package js7.base.io.https

import io.circe.Json
import js7.base.circeutils.CirceUtils.JsonStringInterpolator
import js7.base.io.https.CertificateRole.{Client, Server, Trusted}
import js7.base.test.OurTestSuite
import js7.tester.CirceJsonTester.testJson

final class CertificateRoleTest extends OurTestSuite:

  "JSON" in:
    testJson[CertificateRole](Server, json""" "Server" """)
    testJson[CertificateRole](Client, json""" "Client" """)
    testJson[CertificateRole](Trusted, json""" "Trusted" """)

  "Unknown role is a decoding failure" in:
    val failure = Json.fromString("Unknown").as[CertificateRole]
    assert(failure.left.map(_.message) == Left("Unknown CertificateRole: Unknown"))

  "A Java enum, usable by Java" in:
    // Java: CertificateRole.Server, CertificateRole.values(), switch (role)
    assert(Server.isInstanceOf[java.lang.Enum[?]])
    assert(CertificateRole.values.toSeq == Seq(Server, Client, Trusted))
    assert(CertificateRole.valueOf("Client") == Client)
    assert(Server.name == "Server")

  "Ordering is the declaration order" in:
    assert(Seq(Trusted, Server, Client).sorted == Seq(Server, Client, Trusted))
