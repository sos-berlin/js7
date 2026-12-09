package js7.common.https

import cats.effect.{IO, Resource, ResourceIO}
import cats.syntax.parallel.*
import com.typesafe.config.Config
import fs2.concurrent.SignallingRef
import java.nio.file.attribute.FileTime
import java.nio.file.{Files, Path}
import javax.net.ssl.SSLContext
import js7.base.catsutils.CatsEffectExtensions.catchAsChecked
import js7.base.fs2utils.StreamExtensions.{collectAndFlushOnSilence, interruptWhenF}
import js7.base.io.file.watch.{DirectoryState, DirectoryWatch, DirectoryWatchSettings}
import js7.base.io.https.{Https, HttpsConfig, CertificateWithRole, SSLContextProvider}
import js7.base.log.Logger
import js7.base.log.Logger.syntax.*
import js7.base.monixlike.MonixLikeExtensions.onErrorRestartLoop
import js7.base.problem.Checked
import js7.base.problem.Checked.Ops
import js7.base.service.Service
import js7.base.time.ScalaTime.DurationRichInt
import js7.base.utils.AsyncLock
import js7.base.utils.ScalaUtils.syntax.*
import js7.common.https.SSLContextService.*
import js7.data.event.{Event, EventCalc, EventDrivenState_, MaybeTsKeyedEvent}
import js7.data.server.ServerSettingEvent
import js7.data.server.ServerSettingEvent.CertificateEvent
import scala.util.Try

/** Holds the SSLContexts for HTTPS clients and servers, loaded from the key and trust stores
  * of an HttpsConfig.
  *
  * If the HttpsConfig has neither key store nor trust stores, `sslContext` is None
  * and no directory is watched. The service nevertheless runs.
  *
  * The directories containing the store files are watched.
  * When a store file changes, the SSLContext is reloaded.
  * If reloading fails, the previous SSLContext is retained and the error is logged.
  *
  * `sslContext` returns a new instance only after a successful reload.
  *
  * One service watches all key stores and trust stores (server, client and trusted certificates),
  * and replaces the SSLContexts for outgoing and incoming connections, and the certificates
  * together, after each successful reload.
  *
  * The certificates (the public certificates of the key stores and the trust stores, with their
  * roles) are published after each successful load. `eventCalcStream` turns them into
  * `EventCalc`s, which journal the changes of the certificates.
  * Publishing never waits for a consumer of `eventCalcStream`:
  * a slow consumer gets only the latest certificates.
  * The service neither knows who processes the events, nor where they come from.
  */
final class SSLContextService private(
  val httpsConfig: HttpsConfig,
  settings: => DirectoryWatchSettings,
  /** The latest certificates. A consumer may skip intermediate values. */
  latestCertificates: SignallingRef[IO, Set[CertificateWithRole]])
extends
  Service.StoppableByRequest, SSLContextProvider:

  /** Serializes the reloads (each directory is watched separately), so that an older load
    * cannot replace a newer one, and `certificates` and `latestCertificates` agree.
    * Publication does not wait for consumers. */
  private val changeLock = AsyncLock.dontLog()

  /** Reload failures keep the previous SSLContext. */
  @volatile private var _sslContext: Option[SSLContext] = None
  @volatile private var _serverSSLContext: Option[SSLContext] = None
  @volatile private var _certificates: Set[CertificateWithRole] = Set.empty
  /** The store files' state when the SSLContexts have been loaded. */
  @volatile private var loadedFileState: Vector[Option[(FileTime, Long)]] = Vector.empty

  private lazy val storeFiles: Vector[Path] =
    httpsConfig.files.map(_.toAbsolutePath)

  /** The current SSLContext for outgoing connections.
    * Changes after the certificate files have changed. */
  def sslContext: Option[SSLContext] =
    _sslContext

  /** The current SSLContext for incoming connections.
    * Changes after the certificate files have changed. */
  def serverSSLContext: Option[SSLContext] =
    _serverSSLContext

  /** The current certificates, those of `sslContext` and `serverSSLContext`. */
  def certificates: Set[CertificateWithRole] =
    _certificates

  protected def startService: IO[Service.Running] =
    if httpsConfig.isEmpty then
      runService(untilServiceStopRequested) // do nothing
    else
      startWatching

  private def startWatching: IO[Service.Running] =
    IO:
      // Logged once, at start, because the dual use of a key store may surprise the operator
      for server <- httpsConfig.serverKeyStoreRef
        if httpsConfig.clientKeyStoreRef.contains(server)
      do
        logger.info(
          s"The key store ${server.url} is used as server and as client certificate. " +
            "Set js7.web.https.client-keystore to use a separate client certificate")
    // Take the file state before loading, so that a change during loading is noticed
    .productR(IO.blocking(currentFileState())).flatMap: fileState =>
      // The certificates must be readable at start
      load.map(_.orThrow).flatMap: loaded =>
        changeLock.lock(publish(loaded)).productR:
          IO.defer:
            loadedFileState = fileState
            runService:
              directoryToFileNames.toVector.parTraverse: (directory, fileNames) =>
                watchDirectory(directory, fileNames)
                  .onErrorRestartLoop(()): (t, _, retry) =>
                    IO.defer:
                      logger.error(s"$directory: ${t.toStringWithCauses}", t.nullIfNoStackTrace)
                      retry(()).delayBy(10.s)
              .void
              .background.surround:
                untilServiceStopRequested

  private def directoryToFileNames: Map[Path, Set[String]] =
    storeFiles
      .filter(_.getParent != null)
      .groupMap(_.getParent)(_.getFileName.toString)
      .view.mapValues(_.toSet).toMap

  private def watchDirectory(directory: Path, fileNames: Set[String]): IO[Unit] =
    // The initial state is empty, so that the stream starts with a FileAdded event for each
    // existing file, after the watch has been established. This covers changes between the
    // initial load (or the restart of this watch) and the establishment of the watch.
    // `reload` ignores this event if the files are unchanged.
    DirectoryWatch
      .stream(directory, DirectoryState(Set.empty), settings, isRelevant(fileNames))
      .collectAndFlushOnSilence(settings.directorySilence)
      .foreach: events =>
        reload(events.asSeq.mkString(", "))
      .compile
      .drain

  private def isRelevant(fileNames: Set[String])(file: Path): Boolean =
    fileNames.contains(file.getFileName.toString)

  private def currentFileState(): Vector[Option[(FileTime, Long)]] =
    storeFiles.map: file =>
      Try:
        Files.getLastModifiedTime(file) -> Files.size(file)
      .toOption

  private def reload(reason: String): IO[Unit] =
    // Directories are watched concurrently. The lock lets the later reload see
    // the file state and the result of the earlier one.
    changeLock.lock:
      // Take the file state before loading, so that a change during loading is noticed
      IO.blocking(currentFileState()).flatMap: fileState =>
        if fileState == loadedFileState then
          IO(logger.debug(s"HTTPS certificates are unchanged ($reason)"))
        else
          logger.info(s"Reloading HTTPS certificates due to $reason")
          load.flatMap:
            case Left(problem) =>
              IO:
                logger.warn(s"$problem")
                logger.info(s"HTTPS certificates are not reloaded, the previous ones are retained")
            case Right(loaded) =>
              publish(loaded)
          .productR:
            IO:
              loadedFileState = fileState

  private def load: IO[Checked[Https.Loaded]] =
    IO.blocking:
      logger.debugCall:
        Https.load(httpsConfig)
    .catchAsChecked

  /** Replaces the SSLContexts and the certificates, and publishes the certificates.
    * To be called under `changeLock`. */
  private def publish(loaded: Https.Loaded): IO[Unit] =
    IO.defer:
      _certificates = loaded.certificates
      _serverSSLContext = Some(loaded.serverSSLContext)
      _sslContext = Some(loaded.sslContext) // Atomic replacement
      latestCertificates.set(loaded.certificates)

  /** A stream of EventCalcs which journal the difference between the certificates
    * stored in the state `S` and the currently loaded certificates.
    *
    * The first EventCalc is emitted immediately, and then one after each change of the
    * loaded certificates. Each EventCalc compares the certificates stored in the state
    * at the time it is calculated with the certificates loaded at the time of the change.
    * The EventCalcs are idempotent.
    *
    * A slow consumer does not delay the reload of the certificates. It skips intermediate
    * certificates and gets the latest, which is enough, because each EventCalc compares
    * with the stored certificates.
    * The stream ends when the service stops.
    *
    * @param storedCertificates the certificates stored in the state `S`
    * @param toEvents           converts the certificate events to the events journaled in `S`,
    *                           for example with the key of the server.
    *                           It may add events, for example a missing ServerSetting.
    */
  def eventCalcStream[S <: EventDrivenState_[S, E], E <: Event](
    storedCertificates: S => Set[CertificateWithRole],
    toEvents: (S, Vector[CertificateEvent]) => IterableOnce[MaybeTsKeyedEvent[E]])
  : fs2.Stream[IO, EventCalc[S, E]] =
    // `discrete` begins with the current certificates, so that no change is missed
    latestCertificates.discrete
      .filterWithPrevious(_ != _)
      .interruptWhenF(untilServiceStopRequested)
      .map: certificates =>
        EventCalc.multiple[S, E]: state =>
          toEvents(state, ServerSettingEvent.certificateEvents(
            known = storedCertificates(state),
            current = certificates))

  override def toString = "SSLContextService"


object SSLContextService:
  private val logger = Logger[this.type]

  val EmptyService: ResourceIO[SSLContextService] =
    Resource.eval:
      SignallingRef[IO].of(Set.empty[CertificateWithRole]).map: latestCertificates =>
        new SSLContextService(HttpsConfig.empty, null.asInstanceOf[DirectoryWatchSettings],
          latestCertificates)

  def service(httpsConfig: HttpsConfig, config: Config): ResourceIO[SSLContextService] =
    // DirectoryWatchSettings are read only if needed
    service(httpsConfig, DirectoryWatchSettings.fromConfig(config).orThrow)

  /** The service fails to start if the configured key or trust stores are not readable. */
  def service(httpsConfig: HttpsConfig, settings: => DirectoryWatchSettings)
  : ResourceIO[SSLContextService] =
    for
      latestCertificates <- Resource.eval:
        SignallingRef[IO].of(Set.empty[CertificateWithRole])
      sslContextService <- Service:
        lazy val settings_ = settings
        new SSLContextService(httpsConfig, settings_, latestCertificates)
    yield
      sslContextService
