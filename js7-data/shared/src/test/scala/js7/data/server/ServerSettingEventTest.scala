package js7.data.server

import js7.base.circeutils.CirceUtils.JsonStringInterpolator
import js7.base.crypt.x509.CertificateFingerprint
import js7.base.io.https.CertificateRole.{Client, Server, Trusted}
import js7.base.io.https.CertificateWithRole
import js7.base.test.OurTestSuite
import js7.data.controller.ControllerState
import js7.data.event.{Event, KeyedEvent}
import js7.data.server.ServerSettingEvent.{CertificateAdded, CertificateRemoved}
import js7.data.server.ServerTestData.{otherCert, renewedCert, testCert, testCertPem}
import js7.data.subagent.SubagentId
import js7.tester.CirceJsonTester.testJson

final class ServerSettingEventTest extends OurTestSuite:

  // Computed independently: openssl x509 -outform DER | sha256sum
  private val testFingerprint = CertificateFingerprint(
    "01984cdc1477c4bb5f505d9c7e74e74e9addefbbe7acfd68b02fdf7697ecdc4d")
  private val otherFingerprint = CertificateFingerprint(
    "8229e69840d37eccce64667ea173f478ef63c3f798532d94a67b146fb99e00b8")
  private val renewedFingerprint = CertificateFingerprint(
    "3eaad95c1a418bd9d50be0271f67f00319fea55caea41732144721b590bd7a21")

  "SHA-256 fingerprint" in:
    assert(testCert.sha256Fingerprint == testFingerprint)
    assert(otherCert.sha256Fingerprint == otherFingerprint)
    assert(renewedCert.sha256Fingerprint == renewedFingerprint)

  "A renewed certificate has the same subject, but another fingerprint" in:
    assert(renewedCert.signersDistinguishedName == testCert.signersDistinguishedName)
    assert(renewedCert != testCert)
    assert(renewedFingerprint != testFingerprint)

  "JSON" - {
    "CertificateAdded" in:
      testJson[ServerSettingEvent](
        CertificateAdded(Server, testCert),
        json"""{
          "TYPE": "CertificateAdded",
          "role": "Server",
          "certificate": "$testCertPem"
        }""")

    "CertificateRemoved" in:
      testJson[ServerSettingEvent](
        CertificateRemoved(Trusted, testFingerprint),
        json"""{
          "TYPE": "CertificateRemoved",
          "role": "Trusted",
          "fingerprint": "01984cdc1477c4bb5f505d9c7e74e74e9addefbbe7acfd68b02fdf7697ecdc4d"
        }""")

    "KeyedEvent in ControllerState" in:
      import ControllerState.keyedEventJsonCodec
      testJson[KeyedEvent[Event]](
        ServerSettingPath.subagent(SubagentId("SUBAGENT")) <-:
          CertificateRemoved(Client, testFingerprint),
        json"""{
          "TYPE": "CertificateRemoved",
          "Key": "Subagent:SUBAGENT",
          "role": "Client",
          "fingerprint": "01984cdc1477c4bb5f505d9c7e74e74e9addefbbe7acfd68b02fdf7697ecdc4d"
        }""")
  }

  "certificateEvents" - {
    def server(cert: js7.base.crypt.x509.X509Cert) = CertificateWithRole(cert, Server)
    def client(cert: js7.base.crypt.x509.X509Cert) = CertificateWithRole(cert, Client)
    def trusted(cert: js7.base.crypt.x509.X509Cert) = CertificateWithRole(cert, Trusted)

    "Nothing changed" in:
      assert(ServerSettingEvent.certificateEvents(Set(server(testCert)), Set(server(testCert)))
        .isEmpty)
      assert(ServerSettingEvent.certificateEvents(Set.empty, Set.empty).isEmpty)

    "All added, ordered by role, then subject" in:
      assert(ServerSettingEvent.certificateEvents(Set.empty,
        Set(trusted(otherCert), client(testCert), server(testCert))
      ) == Vector(
        CertificateAdded(Server, testCert),
        CertificateAdded(Client, testCert),
        CertificateAdded(Trusted, otherCert)))

    "The same certificate in another role is another certificate" in:
      assert(ServerSettingEvent.certificateEvents(
        Set(server(testCert)),
        Set(server(testCert), client(testCert))
      ) == Vector(CertificateAdded(Client, testCert)))

    "Removals first, then additions" in:
      assert(ServerSettingEvent.certificateEvents(
        Set(server(testCert)),
        Set(server(otherCert))
      ) == Vector(
        CertificateRemoved(Server, testFingerprint),
        CertificateAdded(Server, otherCert)))

    "Renewed certificate, same subject: the old one is removed and the new one added" in:
      assert(ServerSettingEvent.certificateEvents(
        Set(server(testCert)),
        Set(server(renewedCert))
      ) == Vector(
        CertificateRemoved(Server, testFingerprint),
        CertificateAdded(Server, renewedCert)))

    "Old and renewed certificate with the same subject both stay while they overlap" in:
      // For example, a trust store holds the old and the new CA certificate
      assert(ServerSettingEvent.certificateEvents(
        Set(trusted(testCert)),
        Set(trusted(testCert), trusted(renewedCert))
      ) == Vector(CertificateAdded(Trusted, renewedCert)))
  }
