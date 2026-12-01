package js7.base.io.https

import java.nio.file.Files
import java.nio.file.attribute.FileTime
import javax.net.ssl.SSLContext
import js7.base.log.Logger
import js7.base.log.Logger.syntax.*
import js7.base.utils.ScalaUtils.syntax.RichBoolean
import scala.collection.mutable
import scala.util.Try

trait SSLContextProvider:
  /** The key store and trust stores the SSLContext is loaded from. */
  def httpsConfig: HttpsConfig

  /** The current SSLContext for outgoing connections (with the client certificate),
    * None if there are neither key store nor trust stores.
    *
    * @throws Exception from `static` and `dynamic`, if the stores cannot be read.
    *                   `SSLContextService` has read them at start and doesn't throw here. */
  def sslContext: Option[SSLContext]

  /** The current SSLContext for incoming connections (with the server certificate).
    *
    * The same instance as `sslContext` if client and server use the same key store.
    * None if there is no `sslContext`. */
  def serverSSLContext: Option[SSLContext]

  /** The public certificates of the key stores and the trust stores, as loaded for `sslContext`
    * and `serverSSLContext`, with their roles.
    *
    * Private keys are not included. Empty if there is no `sslContext`. */
  def certificates: Set[CertificateWithRole]

  private val memos = mutable.HashMap.empty[SSLContextProvider.MemoKey[?], (SSLContext, Any)]

  /** Returns `build(sslContext)`, reused as long as `sslContext` is the same instance.
    *
    * Users of the same provider share the value, for example one connection pool per
    * SSLContext. `key` identifies one builder, so use a separate key for each kind of value.
    * `None` if there is no SSLContext.
    *
    * With HttpsConnectionContext, this would let Pekko use the same connection pool for all
    * PekkoHttpClients.
    *
    * Use only for [[org.apache.pekko.http.scaladsl.HttpsConnectionContext]]! */
  final def memoized[A](key: SSLContextProvider.MemoKey[A])(build: SSLContext => A): Option[A] =
    sslContext.map: sslContext =>
      memos.synchronized:
        memos.get(key) match
          case Some((cachedContext, value)) if cachedContext eq sslContext =>
            value.asInstanceOf[A]
          case _ =>
            val value = build(sslContext)
            memos(key) = (sslContext, value)
            value


object SSLContextProvider:

  private val logger = Logger[this.type]

  /** Identifies a value memoized by [[SSLContextProvider.memoized]]. */
  final class MemoKey[A]

  /** Provides no SSLContext. */
  val empty: SSLContextProvider = static(HttpsConfig.empty)

  /** Loads the stores once, when `sslContext` is first accessed. Files are not watched. */
  def static(httpsConfig: HttpsConfig): SSLContextProvider =
    Static(httpsConfig)

  /** Rereads the stores when a store file has changed since the last access.
    *
    * Each access checks the files' modification times, which is cheap.
    * `sslContext` returns the same instance until a file has changed, so callers may cache
    * resources by reference equality.
    * If the stores cannot be read, `sslContext` throws, and the next access tries again.
    * Only stores in files are checked.
    *
    * If httpsConfig is empty then [[empty]] is returned.
    */
  def dynamic(httpsConfig: HttpsConfig): SSLContextProvider =
    if !httpsConfig.isEmpty then
      Dynamic(httpsConfig)
    else
      empty

  private final case class Static(httpsConfig: HttpsConfig) extends SSLContextProvider:
    private lazy val loaded: Option[Https.Loaded] =
      logger.debugCall("Static loaded"):
        (!httpsConfig.isEmpty) ? Https.load(httpsConfig)

    def sslContext: Option[SSLContext] =
      loaded.map(_.sslContext)

    def serverSSLContext: Option[SSLContext] =
      loaded.map(_.serverSSLContext)

    def certificates: Set[CertificateWithRole] =
      loaded.fold(Set.empty)(_.certificates)

    override def toString = "SSLContextProvider.Static"


  final class Dynamic private[SSLContextProvider](val httpsConfig: HttpsConfig)
  extends SSLContextProvider:

    private val hasStores = !httpsConfig.isEmpty
    private val files = httpsConfig.files
    private var state: Option[(Seq[Option[FileTime]], Https.Loaded)] = None

    def sslContext: Option[SSLContext] =
      loaded.map(_.sslContext)

    def serverSSLContext: Option[SSLContext] =
      loaded.map(_.serverSSLContext)

    def certificates: Set[CertificateWithRole] =
      loaded.fold(Set.empty)(_.certificates)

    private def loaded: Option[Https.Loaded] =
      hasStores thenMaybe:
        synchronized:
          val fileTimes = files.map(file => Try(Files.getLastModifiedTime(file)).toOption)
          state match
            case Some((`fileTimes`, loaded)) =>
              Some(loaded)
            case _ =>
              // Log only when loading, because this is called for each HTTP request
              val loaded = logger.debugCall("Dynamic load"):
                Https.load(httpsConfig)
              state = Some(fileTimes -> loaded)
              Some(loaded)

    override def toString = "SSLContextProvider.Dynamic"
