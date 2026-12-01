package js7.base.io.https

import com.typesafe.config.ConfigFactory
import java.nio.file.Paths
import js7.base.generic.SecretString
import js7.base.problem.Problem
import js7.base.test.OurTestSuite

final class KeyStoreRefTest extends OurTestSuite:

  private val configDirectory = Paths.get("/CONFIG")

  private val serverRef = KeyStoreRef(Paths.get("/CONFIG/server.p12"), None,
    SecretString("STORE"), SecretString("KEY"))

  private val clientRef = KeyStoreRef(Paths.get("/CONFIG/client.p12"), None,
    SecretString("CSTORE"), SecretString("CKEY"))

  "No key store" in:
    assert(KeyStoreRef.clientAndCommonFromConfig(ConfigFactory.empty, configDirectory) ==
      Right((None, None)))
    assert(KeyStoreRef.clientFromConfig(ConfigFactory.empty, configDirectory) ==
      Left(Problem("Missing configuration key 'js7.web.https.keystore'")))

  "Only js7.web.https.keystore is used for the client, too" in:
    val config = ConfigFactory.parseString("""
      js7.web.https.keystore {
        file = "/CONFIG/server.p12"
        store-password = "STORE"
        key-password = "KEY"
      }""")
    assert(KeyStoreRef.clientAndCommonFromConfig(config, configDirectory) ==
      Right((Some(serverRef), Some(serverRef))))
    assert(KeyStoreRef.clientFromConfig(config, configDirectory) == Right(serverRef))

  "js7.web.https.client-keystore is used for the client, js7.web.https.keystore for the server" in:
    val config = ConfigFactory.parseString("""
      js7.web.https.keystore {
        file = "/CONFIG/server.p12"
        store-password = "STORE"
        key-password = "KEY"
      }
      js7.web.https.client-keystore {
        file = "/CONFIG/client.p12"
        store-password = "CSTORE"
        key-password = "CKEY"
      }""")
    assert(KeyStoreRef.clientAndCommonFromConfig(config, configDirectory) ==
      Right((Some(clientRef), Some(serverRef))))
    assert(KeyStoreRef.clientFromConfig(config, configDirectory) == Right(clientRef))

  "Only js7.web.https.client-keystore" in:
    val config = ConfigFactory.parseString("""
      js7.web.https.client-keystore {
        file = "/CONFIG/client.p12"
        store-password = "CSTORE"
        key-password = "CKEY"
      }""")
    assert(KeyStoreRef.clientAndCommonFromConfig(config, configDirectory) ==
      Right((Some(clientRef), None)))
    assert(KeyStoreRef.clientFromConfig(config, configDirectory) == Right(clientRef))

  "Missing store-password is an error" in:
    val config = ConfigFactory.parseString("""
      js7.web.https.keystore.file = "/CONFIG/server.p12"
      """)
    assert(KeyStoreRef.clientAndCommonFromConfig(config, configDirectory).isLeft)
