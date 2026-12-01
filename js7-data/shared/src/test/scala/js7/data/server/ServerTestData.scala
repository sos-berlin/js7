package js7.data.server

import js7.base.crypt.x509.X509Cert
import js7.base.problem.Checked.Ops

object ServerTestData:

  // openssl req -x509 -newkey ec -pkeyopt ec_paramgen_curve:prime256v1 -days 36500 -nodes \
  //   -subj '/CN=TEST-SERVER/O=JS7' -keyout test.key -out test.crt
  val testCertPem: String =
    """-----BEGIN CERTIFICATE-----
      |MIIBnjCCAUWgAwIBAgIUB+DEs0RN+P4RicVSOCepTh3I8S4wCgYIKoZIzj0EAwIw
      |JDEUMBIGA1UEAwwLVEVTVC1TRVJWRVIxDDAKBgNVBAoMA0pTNzAgFw0yNjExMTIx
      |MTU3NDlaGA8yMTI2MTAxOTExNTc0OVowJDEUMBIGA1UEAwwLVEVTVC1TRVJWRVIx
      |DDAKBgNVBAoMA0pTNzBZMBMGByqGSM49AgEGCCqGSM49AwEHA0IABDx298fBTcQ1
      |cK0P5fGiYh6DkCcLxmRDyAFyJ49e6rFEC5VBGZIWn8bSzDDPsRZvnmGKhd0IeQBy
      |N9Vw7rXuhFKjUzBRMB0GA1UdDgQWBBQyy8XvdQT9QE+KlKh1Ah97E61iWTAfBgNV
      |HSMEGDAWgBQyy8XvdQT9QE+KlKh1Ah97E61iWTAPBgNVHRMBAf8EBTADAQH/MAoG
      |CCqGSM49BAMCA0cAMEQCIETJouWpTldHOjOo/zEaTnk5WlI/vMrxa1HSF4xSpsgF
      |AiBV0ifoTJRtwaVEeeVtCUeVRd7Qb/B5+aX4fl8zi3z+gw==
      |-----END CERTIFICATE-----
      |""".stripMargin

  val testCert: X509Cert =
    X509Cert.fromPem(testCertPem, checkExpiry = None).orThrow

  // Same, with -subj '/CN=OTHER-SERVER/O=JS7'
  val otherCertPem: String =
    """-----BEGIN CERTIFICATE-----
      |MIIBoTCCAUegAwIBAgIUB+RAVTVSFmqGA3yEgWfd0tAZkZEwCgYIKoZIzj0EAwIw
      |JTEVMBMGA1UEAwwMT1RIRVItU0VSVkVSMQwwCgYDVQQKDANKUzcwIBcNMjYxMTEy
      |MTIxMzE4WhgPMjEyNjEwMTkxMjEzMThaMCUxFTATBgNVBAMMDE9USEVSLVNFUlZF
      |UjEMMAoGA1UECgwDSlM3MFkwEwYHKoZIzj0CAQYIKoZIzj0DAQcDQgAE1fG46ITj
      |RLuU31nGZtDdqH6HDIFluN7EKTAf3rYSYE08pwupjXp0BaAE7MwmL//rVwOKkOcn
      |l8OfTHtaRWvTBqNTMFEwHQYDVR0OBBYEFCN56aff9J0TcFVMCetSI9Y4mV/9MB8G
      |A1UdIwQYMBaAFCN56aff9J0TcFVMCetSI9Y4mV/9MA8GA1UdEwEB/wQFMAMBAf8w
      |CgYIKoZIzj0EAwIDSAAwRQIgH8tR3hyPEOM4ghoZ7TwhJqgHk5XwHO/J0jyIitUP
      |rdkCIQDiMszMNeyB/TsRItMgpS789RCmwrlkfmstnkkFf+0CBA==
      |-----END CERTIFICATE-----
      |""".stripMargin

  val otherCert: X509Cert =
    X509Cert.fromPem(otherCertPem, checkExpiry = None).orThrow

  /** A renewed certificate: the same subject as `testCert`, but another certificate. */
  // Same, with another key
  val renewedCertPem: String =
    """-----BEGIN CERTIFICATE-----
      |MIIBnjCCAUWgAwIBAgIUVLSSTqvLxKf9GbOzS1FRgQAzQ+IwCgYIKoZIzj0EAwIw
      |JDEUMBIGA1UEAwwLVEVTVC1TRVJWRVIxDDAKBgNVBAoMA0pTNzAgFw0yNjEyMDEw
      |ODU0MzdaGA8yMTI2MTEwNzA4NTQzN1owJDEUMBIGA1UEAwwLVEVTVC1TRVJWRVIx
      |DDAKBgNVBAoMA0pTNzBZMBMGByqGSM49AgEGCCqGSM49AwEHA0IABCgNis0zxq4x
      |5ThzI300NqiwoDa8+SSSvaAHy0FLkduXQn1c93Kusc1C5k14AOdNfYta9eBQay12
      |E105kU1g8/qjUzBRMB0GA1UdDgQWBBSm/v71lS8QejZK0UtJ1L7Zax+39zAfBgNV
      |HSMEGDAWgBSm/v71lS8QejZK0UtJ1L7Zax+39zAPBgNVHRMBAf8EBTADAQH/MAoG
      |CCqGSM49BAMCA0cAMEQCICSjar4rKOY13q5iWo5kYNDMSHCEx3tn0eH2pLl+KZAZ
      |AiAgCpBwiZP9/aMpZLakduk79/KHnq0QiqDh6fze1NuxlQ==
      |-----END CERTIFICATE-----
      |""".stripMargin

  val renewedCert: X509Cert =
    X509Cert.fromPem(renewedCertPem, checkExpiry = None).orThrow
