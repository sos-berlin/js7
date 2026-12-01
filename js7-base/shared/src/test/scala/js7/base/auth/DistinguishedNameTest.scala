package js7.base.auth

import io.circe.Json
import js7.base.circeutils.CirceUtils.JsonStringInterpolator
import js7.base.generic.GenericString.EmptyStringProblem
import js7.base.problem.Problem
import js7.base.test.OurTestSuite
import js7.tester.CirceJsonTester.testJson

/**
  * @author Joacim Zschimmer
  */
final class DistinguishedNameTest extends OurTestSuite:
  "check" in:
    assert(DistinguishedName.checked("") == Left(EmptyStringProblem("DistinguishedName")))
    assert(DistinguishedName.checked(" ") == Left(EmptyStringProblem("DistinguishedName")))
    assert(DistinguishedName.checked("X") == Left(Problem("Invalid Distinguished Name - improperly specified input name: X")))
    assert(DistinguishedName.checked("UNKNOWN=X") == Left(Problem("Invalid Distinguished Name - improperly specified input name: UNKNOWN=X")))
    assert(DistinguishedName.checked("CN=common name") == Right(DistinguishedName("CN=common name")))

  "DistinguishedName, equal" in:
    val a = DistinguishedName("CN=Common Name,L=Lummerland")
    val b = DistinguishedName("  cn = COMMON name ,  l  =  LummerLand ")
    assert(a == b)

  "string representation is normalized" in:
    assert(DistinguishedName("CN=common name,L=Lummerland").string == "CN=common name, L=Lummerland")
    assert(DistinguishedName(" cn = common name ,  L=Lummerland ").string == "CN=common name, L=Lummerland")

  "openssl notation is rejected" in:
    assert(DistinguishedName.checked("/L=Lummerland/CN=common name") ==
      Left(Problem("Invalid Distinguished Name - improperly specified input name: /L=Lummerland/CN=common name")))

  "JSON" in:
    testJson(
      DistinguishedName("CN=common name, L=Lummerland"),
      json""" "CN=common name, L=Lummerland" """)

  "Invalid JSON is a decoding failure with the problem's message" in:
    val checked = Json.fromString("X").as[DistinguishedName]
    assert(checked.left.map(_.message) ==
      Left("Invalid Distinguished Name - improperly specified input name: X"))
    assert(Json.fromString("").as[DistinguishedName].isLeft)
