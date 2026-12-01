package js7.tests

import js7.base.io.https.SSLContextProvider
import js7.base.time.ScalaTime.*
import js7.base.web.Uri
import js7.common.pekkoutils.Pekkos
import js7.common.pekkoutils.Pekkos.newActorSystem
import js7.common.http.PekkoHttpClient
import org.apache.pekko.actor.ActorSystem
import scala.concurrent.ExecutionContext

/**
  * @author Joacim Zschimmer
  */
final class SimplePekkoHttpClient(
  label: String,
  protected val baseUri: Uri,
  protected val uriPrefixPath: String)
  (using ec: ExecutionContext)
extends PekkoHttpClient:

  protected val name = label
  protected val sslContextProvider = SSLContextProvider.empty
  implicit val actorSystem: ActorSystem =
    newActorSystem(label, executionContext = ec)

  protected def userAndPassword = None

  protected def sessionToken = None

  override def close() =
    super.close()
    Pekkos.terminateAndWait(actorSystem, 99.s)
