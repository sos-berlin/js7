package js7.subagent

import cats.effect.std.{AtomicCell, Supervisor}
import cats.effect.unsafe.{IORuntime, Scheduler}
import cats.effect.{Deferred, FiberIO, IO, Resource, ResourceIO}
import cats.syntax.foldable.*
import cats.syntax.option.*
import cats.syntax.traverse.*
import com.typesafe.config.Config
import java.nio.file.Path
import java.time.ZoneId
import js7.base.Js7Version
import js7.base.auth.{SessionToken, SimpleUser}
import js7.base.bean.MBeanUtils.registerStaticMBean
import js7.base.catsutils.Environment.{TaggedResource, environment}
import js7.base.catsutils.{Environment, OurIORuntimeRegister}
import js7.base.config.Js7Conf
import js7.base.configutils.Configs.RichConfig
import js7.base.crypt.generic.DirectoryWatchingSignatureVerifier
import js7.base.eventbus.StandardEventBus
import js7.base.fs2utils.StreamExtensions.>
import js7.base.io.file.FileUtils.provideFile
import js7.base.io.file.FileUtils.syntax.*
import js7.base.io.process.ProcessSignal
import js7.base.io.process.ProcessSignal.SIGKILL
import js7.base.log.Logger
import js7.base.log.Logger.syntax.*
import js7.base.log.log4j.Log4j
import js7.base.log.reader.{LogDirectoryIndex, LogDirectoryMXBean}
import js7.base.monixutils.SimpleLock
import js7.base.problem.Checked
import js7.base.problem.Checked.*
import js7.base.service.{MainService, Service}
import js7.base.stream.Numbered
import js7.base.thread.IOExecutor
import js7.base.time.{AlarmClock, Timestamp, WallClock}
import js7.base.utils.CatsUtils.syntax.RichResource
import js7.base.utils.ScalaUtils.syntax.*
import js7.base.utils.{Allocated, Missing, ProgramTermination, ScalaUtils, SetOnce}
import js7.base.web.Uri
import js7.common.https.SSLContextService
import js7.common.pekkohttp.web.PekkoWebServer
import js7.common.pekkohttp.web.session.SessionRegister
import js7.common.pekkoutils.Pekkos
import js7.common.system.ThreadPools.unlimitedExecutionContextResource
import js7.core.command.CommandMeta
import js7.core.journal.Journaling.eventCalcsToJournal
import js7.data.controller.ControllerId
import js7.data.event.EventId
import js7.data.event.KeyedEvent.NoKey
import js7.data.order.OrderEvent.OrderProcessed
import js7.data.order.{Order, OrderId}
import js7.data.server.ServerSettingEvent.{CertificateAdded, CertificateEvent, CertificateRemoved}
import js7.data.subagent.Problems.{SubagentAlreadyDedicatedProblem, SubagentNotDedicatedProblem}
import js7.data.subagent.SubagentCommand.{DedicateSubagent, ShutDown}
import js7.data.subagent.SubagentEvent.{SubagentCertificateAdded, SubagentCertificateRemoved}
import js7.data.subagent.{SubagentCommand, SubagentEvent, SubagentId, SubagentRunId, SubagentState}
import js7.data.value.expression.Expression
import js7.journal.configuration.JournalConf
import js7.journal.memory.MemoryJournal
import js7.launcher.configuration.JobLauncherConf
import js7.launcher.crashpidfile.{CrashPidFile, CrashPidFileService}
import js7.launcher.process.PipedProcess
import js7.subagent.Subagent.*
import js7.subagent.configuration.SubagentConf
import js7.subagent.web.SubagentWebServer
import org.apache.pekko.actor.ActorSystem
import scala.collection.mutable

final class Subagent private(
  val webServer: PekkoWebServer,
  directorRouteVariable: DirectorRouteVariable,
  toForDirector: Subagent => ForDirector,
  val journal: MemoryJournal[SubagentState],
  signatureVerifier: DirectoryWatchingSignatureVerifier,
  val logDirectoryIndex: LogDirectoryIndex,
  val conf: SubagentConf,
  jobLauncherConf: JobLauncherConf,
  val testEventBus: StandardEventBus[Any],
  shuttingDown: AtomicCell[IO, Option[ShutDown]],
  supervisor: Supervisor[IO])
  (using ioRuntime: IORuntime)
extends MainService, Service.StoppableByRequest:
  subagent =>

  protected type Termination = ProgramTermination

  if conf.scriptInjectionAllowed then logger.info("SIGNED SCRIPT INJECTION IS ALLOWED")

  val subagentRunId: SubagentRunId = SubagentRunId.fromJournalId(journal.journalId)
  private[subagent] val commandExecutor =
    SubagentCommandExecutor(this, signatureVerifier, supervisor)
  private val dedicatedAllocated =
    SetOnce[Allocated[IO, DedicatedSubagent]](SubagentNotDedicatedProblem)
  private val dedicateLock = SimpleLock[IO]()

  private val whenTerminated = Deferred.unsafe[IO, ProgramTermination]

  val forDirector: ForDirector = toForDirector(this)

  protected def startService =
    runService:
      IO.race(
        untilServiceStopRequested *>
          // A local Subagent should already have been shutdown by the Director.
          // Then the following shutdown has no effect.
          shutdown(
            ShutDown(
              processSignal = Some(SIGKILL),
              dropEventsAfter = Some(conf.shutdownDropEventsAfter)),
            CommandMeta.system("Subagent stop")),
        untilTerminated)
      .void

  def isShuttingDown: Boolean =
    dedicatedAllocated.toOption.fold(false)(_.allocatedThing.isShuttingDown)

  def untilTerminated: IO[ProgramTermination] =
    whenTerminated.get

  def shutdown(cmd: ShutDown, meta: CommandMeta): IO[ProgramTermination] =
    import cmd.{dropEventsAfter, processSignal}
    logger.debugIO:
      whenTerminated.tryGet.flatMap:
        _.map(IO.pure).getOrElse:
          shuttingDown.getAndSet(Some(cmd)).flatMap:
            case None =>
              IO:
                logger.info(s"❗ $cmd • $meta")
              .productR:
                dedicatedAllocated.toOption.foldMapM: allocated =>
                  allocated.allocatedThing
                    .stop(processSignal, dropEventsAfter = dropEventsAfter)
                    .guarantee(allocated.release)
              .productR:
                shuttingDown.get
              .map: maybeCurrentCmd =>
                ProgramTermination(restart = maybeCurrentCmd.getOrElse(cmd).restart)
              .flatMap: termination =>
                whenTerminated.complete(termination).as(termination)

            case Some(_) =>
              cmd.processSignal.foldMapM:
                killAllProcesses
              .productR:
                // Update parameters used for ProgramTermination
                shuttingDown.update:
                  _.map: currentShutdown =>
                    currentShutdown.copy(
                      restart = currentShutdown.restart | cmd.restart)
              .productR:
                whenTerminated.get

  def registerDirectorRoute(toRoute: DirectorRouteVariable.ToRoute): ResourceIO[Unit] =
    logger.debugResource:
      directorRouteVariable.registeringRouteResource(toRoute)

  def executeCommand(cmd: SubagentCommand.Queueable, meta: CommandMeta)
  : IO[Checked[SubagentCommand.Response]] =
    commandExecutor.executeCommand(Numbered(0, cmd), meta)

  def executeDedicateSubagent(cmd: DedicateSubagent): IO[Checked[DedicateSubagent.Response]] =
    dedicateLock.surround:
      dedicatedAllocated.toOption match
        case Some(Allocated(existing, _)) =>
          IO:
            handleDuplicateDedication(cmd, existing).onProblem: problem =>
              logger.warn(s"$cmd => $problem")
        case None =>
          DedicatedSubagent
            .service(cmd.subagentId, subagentRunId, commandExecutor, journal,
              cmd.agentPath, cmd.agentRunId, cmd.controllerId, jobLauncherConf, conf)
            .toAllocated.map: allocated =>
              dedicatedAllocated := allocated
              Log4j.putGlobal("js7.serverId", cmd.subagentId.toString)
              logger.info(s"Subagent dedicated as ${cmd.subagentId} to ${cmd.agentPath}, is ready")
          .as(Checked.unit)
    .rightAs:
      DedicateSubagent.Response(subagentRunId, EventId.BeforeFirst, Js7Version)

  /** Maybe the duplicate command is idempotent? */
  private def handleDuplicateDedication(cmd: DedicateSubagent, existing: DedicatedSubagent)
  : Checked[Unit] =
    val errors = mutable.Buffer.empty[String]
    if existing.subagentId != cmd.subagentId then
      errors += s"Renaming dedication as ${cmd.subagentId} rejected"
    if existing.agentPath != cmd.agentPath then
      errors += s"Subagent is already dedicated to ${existing.agentPath}"
    if existing.controllerId != cmd.controllerId then
      errors += s"Subagent is dedicated to ${existing.agentPath} of alien ${existing.controllerId}"
    else if existing.agentPath == cmd.agentPath && existing.agentRunId != cmd.agentRunId then
      errors += s"Subagent is dedicated to a past or alien ${existing.agentPath}"
    if errors.isEmpty && existing.isUsed then
      errors += s"Subagent is already in use"
    errors.isEmpty !!
      SubagentAlreadyDedicatedProblem(reasons = errors.mkString(", "))

  def startOrderProcess(
    order: Order[Order.Processing],
    executeDefaultArguments: Map[String, Expression],
    timeoutAt: Option[Timestamp])
  : IO[Checked[FiberIO[OrderProcessed]]] =
    IO(checkedDedicatedSubagent)
      .flatMapT(_.startOrderProcess(order, executeDefaultArguments, timeoutAt))

  def killAllProcesses(signal: ProcessSignal): IO[Unit] =
    dedicatedAllocated.toOption.foldMapM:
      _.allocatedThing.killAllProcesses(signal)

  def killProcess(orderId: OrderId, signal: ProcessSignal): IO[Checked[Unit]] =
    subagent.checkedDedicatedSubagent.traverse:
      _.killProcess(orderId, signal)

  def detachProcessedOrders(untilEventId: EventId): IO[Checked[Unit]] =
    IO(checkedDedicatedSubagent).flatMapT:
      _.detachProcessedOrders(untilEventId).map(Right(_))

  def releaseEvents(eventId: EventId): IO[Checked[Unit]] =
    IO(checkedDedicatedSubagent).flatMapT:
      _.releaseEvents(eventId)

  def controllerId: Option[ControllerId] =
    maybeDedicatedSubagent.map(_.controllerId)

  def subagentId: Option[SubagentId] =
    maybeDedicatedSubagent.map(_.subagentId)

  def isDedicated: Boolean =
    dedicatedAllocated.isDefined

  private[subagent] def checkedDedicatedSubagent: Checked[DedicatedSubagent] =
    dedicatedAllocated.checked.map(_.allocatedThing)

  private[subagent] def maybeDedicatedSubagent: Option[DedicatedSubagent] =
    dedicatedAllocated.toOption.map(_.allocatedThing)

  def suppressJournalLogging(suppressed: Boolean): Unit =
    journal.suppressLogging(suppressed)

  override def toString =
    s"Subagent${dedicatedAllocated.toOption.map(_.allocatedThing.longName).fold("")(o => s"($o)")}"

  def localUri: Uri =
    webServer.localUri


object Subagent:
  private val logger = Logger[this.type]

  def service(conf: SubagentConf, testWiring: TestWiring)
    (using ioRuntime: IORuntime)
  : ResourceIO[(Subagent, SubagentConf)] =
    given config: Config = conf.config
    given ZoneId = ZoneId.systemDefault
    given Scheduler = ioRuntime.scheduler

    val alarmClockCheckingInterval = config.finiteDuration("js7.time.clock-setting-check-interval")
      .orThrow
    val useVirtualForBlocking = config.getBoolean("js7.job.execution.use-virtual-for-blocking-job")
    val journalConf = JournalConf.fromConfig(config)
    val env = OurIORuntimeRegister.toEnvironment(ioRuntime)

    logger.debugResource:
      import testWiring.testEventBus
      for
        _ <- OurIORuntimeRegister.toEnvironment(ioRuntime).registerMultiple(testWiring.envResources)
        _ <- Js7Conf.registerInEnvironment[IO](env, conf.config)
        _ <- Environment.getOrRegister[WallClock](Resource.pure(WallClock))
        _ <- registerStaticMBean("Process", PipedProcess.ProcessMXBean_)
        pidFile <- CrashPidFileService.file(CrashPidFile.dataDirToFile(conf.dataDirectory))
        actorSystem <- Pekkos.actorSystemResource(conf.name, config)
        sessionRegister <- SessionRegister.service(SubagentSession(_), config)
        systemSessionToken <- sessionRegister
          .placeSessionTokenInDirectory(SimpleUser.System, conf.workDirectory)
        // Stop Subagent _after_ web service to allow Subagent to execute last commands!
        subagentDeferred <- Deferred[IO, Subagent].toResource
        directorRouteVariable = new DirectorRouteVariable
        webServer <- SubagentWebServer.service(
          subagentDeferred.get, directorRouteVariable.directorRoutes, sessionRegister, conf)
          (using actorSystem, ioRuntime)
        _ <- provideUriFile(conf, webServer.localHttpUri)
        // For BlockingInternalJob (thread-blocking Java jobs)
        iox <- environment[IOExecutor].toResource
        blockingInternalJobEC <-
          unlimitedExecutionContextResource[IO](
            s"${conf.name} blocking-job", virtual = useVirtualForBlocking)
        clock <- Environment.getOrRegister[AlarmClock]:
          AlarmClock.resource[IO](Some(alarmClockCheckingInterval))
        jobLauncherConf = conf.toJobLauncherConf(iox, blockingInternalJobEC, clock, pidFile).orThrow
        signatureVerifier <- DirectoryWatchingSignatureVerifier.Provider(clock, config)
          .prepare.orThrow
          .toResource(onUpdated = () => testEventBus.publish(ItemSignatureKeysUpdated))
        _ <- LogDirectoryMXBean.register[IO](conf.logDirectory)
        logDirectoryIndex <- LogDirectoryIndex.resource(conf.logDirectory)
        journal <- MemoryJournal.service(
          SubagentState.empty,
          size = config.getInt("js7.journal.memory.event-count"),
          waitingFor = "Agent Director taking over events,",
          infoLogEvents = JournalConf.infoLogEvents(config))
        sslContextService <- SSLContextService.service(conf.httpsConfig, conf.config)
        // Journals the certificates loaded at start (the MemoryJournal is empty),
        // and later changes
        _ <- journalCertificates(sslContextService, journal).background
        conf <- Resource.pure(conf.copy(
          maybeSSLContextProvider = Some(sslContextService)))
        shuttingDownAtomic <- AtomicCell[IO].of(none[ShutDown]).toResource
        supervisor <- Supervisor[IO]
        subagent <- Service.resource:
          new Subagent(
            webServer, directorRouteVariable,
            ForDirector(
              _, signatureVerifier, sessionRegister, systemSessionToken, testEventBus, actorSystem),
            journal, signatureVerifier, logDirectoryIndex,
            conf, jobLauncherConf, testEventBus,
            shuttingDownAtomic, supervisor)
        _ <- subagentDeferred.complete(subagent).toResource
      yield
        logger.info("Subagent is ready to be dedicated" + "\n" + "─" * 80)
        subagent -> conf

  /** Journals the Subagent's certificate events for the Director.
    *
    * The Subagent does not know its SubagentId before it is dedicated, so the events carry
    * no ServerSettingPath. The Director translates them to ServerSettingEvents. */
  private def journalCertificates(
    sslContextService: SSLContextService,
    journal: MemoryJournal[SubagentState])
  : IO[Unit] =
    sslContextService.journalStream[SubagentState, SubagentEvent](
      storedCertificates = _.certificates,
      toEvents = (_, events) => events.map(toSubagentEvent).map(NoKey <-: _)
    ) > eventCalcsToJournal(journal)

  private def toSubagentEvent(event: CertificateEvent): SubagentEvent =
    event match
      case CertificateAdded(role, certificate) => SubagentCertificateAdded(role, certificate)
      case CertificateRemoved(role, fingerprint) => SubagentCertificateRemoved(role, fingerprint)

  private def provideUriFile(conf: SubagentConf, uri: Checked[Uri]): ResourceIO[Path] =
    provideFile[IO](conf.workDirectory / "http-uri")
      .evalTap: file =>
        IO.blocking:
          for uri <- uri do file := s"$uri/subagent"


  /** Some objects the local Subagent provides for the Director. */
  final case class ForDirector(
    subagent: Subagent,
    signatureVerifier: DirectoryWatchingSignatureVerifier,
    sessionRegister: SessionRegister[SubagentSession],
    systemSessionToken: SessionToken,
    testEventBus: StandardEventBus[Any],
    actorSystem: ActorSystem)


  type ItemSignatureKeysUpdated = ItemSignatureKeysUpdated.type
  case object ItemSignatureKeysUpdated


  final case class TestWiring private(
    testEventBus: StandardEventBus[Any],
    envResources: Seq[Environment.TaggedResource[IO, ?]])

  object TestWiring:
    val empty: TestWiring = TestWiring()

    def apply(
      testEventBus: StandardEventBus[Any] = StandardEventBus(),
      envResources: Seq[Environment.TaggedResource[IO, ?]] = Nil,
      clock: AlarmClock | Missing = Missing)
    : TestWiring =
      new TestWiring(
        testEventBus,
        envResources ++
          clock.toOption.toSeq.flatMap: alarmClock =>
            Seq(
              TaggedResource.eval(IO.pure[AlarmClock](alarmClock)),
              TaggedResource.eval(IO.pure[WallClock](alarmClock))))
