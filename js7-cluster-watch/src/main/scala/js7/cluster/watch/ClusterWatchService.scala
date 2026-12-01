package js7.cluster.watch

import cats.data.NonEmptyList
import cats.effect.{IO, ResourceIO}
import com.typesafe.config.Config
import fs2.Stream
import js7.base.catsutils.CatsEffectExtensions.left
import js7.base.config.Js7Config.defaultConfig
import js7.base.configutils.Configs.RichConfig
import js7.base.log.Logger
import js7.base.log.Logger.syntax.*
import js7.base.problem.Checked
import js7.base.problem.Checked.RichCheckedF
import js7.base.service.{MainService, Service}
import js7.base.utils.Atomic.extensions.*
import js7.base.utils.CatsUtils.Nel
import js7.base.utils.CatsUtils.syntax.mkString
import js7.base.utils.ScalaUtils.syntax.{RichEither, RichEitherF, RichThrowable}
import js7.base.utils.{Atomic, DelayConf, Delayer, ProgramTermination}
import js7.base.web.HttpClient
import js7.base.web.HttpClient.HttpException
import js7.cluster.watch.ClusterWatch.{Confirmed, OnNodeLossEventConfirmRequired}
import js7.cluster.watch.ClusterWatchService.*
import js7.cluster.watch.api.HttpClusterNodeApi
import js7.common.http.PekkoHttpClient
import js7.common.pekkohttp.web.MinimumWebServer
import js7.common.pekkoutils.Pekkos.actorSystemResource
import js7.data.cluster.ClusterState.HasNodes
import js7.data.cluster.ClusterWatchProblems.ClusterWatchRequestDoesNotMatchProblem
import js7.data.cluster.ClusterWatchingCommand.ClusterWatchConfirm
import js7.data.cluster.{ClusterWatchId, ClusterWatchRequest, ClusterWatchRunId}
import org.apache.pekko.actor.ActorSystem
import scala.concurrent.duration.FiniteDuration

final class ClusterWatchService private(
  val clusterWatchId: ClusterWatchId,
  nodeApis: Nel[HttpClusterNodeApi],
  label: String,
  keepAlive: FiniteDuration,
  retryDelays: NonEmptyList[FiniteDuration],
  onClusterStateChanged: HasNodes => Unit,
  requireFailoverConfirmation: Boolean,
  onNodeLossEventConfirmRequired: OnNodeLossEventConfirmRequired)
extends
  MainService, Service.StoppableByCancel:

  protected type Termination = ProgramTermination

  // Public for test
  val clusterWatch = ClusterWatch(
    label = label,
    onClusterStateChanged = onClusterStateChanged,
    requireFailoverConfirmation = requireFailoverConfirmation,
    onNodeLossEventConfirmRequired = onNodeLossEventConfirmRequired)
  val clusterWatchRunId: ClusterWatchRunId = ClusterWatchRunId.random()
  private val delayConf = DelayConf(retryDelays, resetWhen = retryDelays.last)

  export clusterWatch.{manuallyConfirmNodeLoss, clusterNodeLossEventToBeConfirmed, clusterState}

  protected def startService =
    startServiceAndLog(logger, nodeApis.mkString(", ")):
      run

  val untilTerminated: IO[ProgramTermination] =
    untilServiceStopped.as(ProgramTermination())

  private def run: IO[Unit] =
    delayConf.onErrorLoop(toString):
      Stream.iterable(nodeApis.toList).map: nodeApi =>
        val watchedNode = WatchedNode(nodeApi)
        watchedNode.stream.map(watchedNode -> _)
      .parJoinUnbounded
      .evalMap: (watchedNode, request) =>
        // Synchronize requests from both nodes
        request.correlId.bind:
          watchedNode.processRequest(request)
      .compile.drain

  override def toString = s"ClusterWatchService($clusterWatchId)"


  private final class WatchedNode(nodeApi: HttpClusterNodeApi):
    private val streamFailed = Atomic(false)

    def stream: Stream[IO, ClusterWatchRequest] =
      streamAgainAndAgain(clusterWatchRequestStream)

    private def streamAgainAndAgain[A](stream: Stream[IO, A]): Stream[IO, A] =
      Delayer.stream[IO](delayConf).flatMap: _ =>
        stream.handleErrorWith: t =>
          logger.warn(s"🔴 $nodeApi => ${t.toStringWithCauses}")
          streamFailed := true
          Stream.empty

    private def clusterWatchRequestStream: Stream[IO, ClusterWatchRequest] =
      logger.traceStream("clusterWatchRequestStream", nodeApi):
        Stream.force:
          nodeApi.retryUntilReachable():
            nodeApi.clusterWatchRequestStream(clusterWatchId,
              keepAlive = Some(keepAlive),
              dontLog = !PekkoHttpClient.logHeartbeat)
        .attempt.evalMap:
          case Left(t: HttpException) if t.statusInt == 503 /*Service unavailable*/ =>
            IO.left(t) // Trigger error loop
          case attempted =>
            IO:
              if attempted.isRight && streamFailed.getAndSet(false) then
                logger.info(s"🟢 $nodeApi is being watched again")
              HttpClient.attemptedToChecked(attempted)
        .rethrow
        .map(_.orThrow)

    def processRequest(request: ClusterWatchRequest): IO[Unit] =
      clusterWatch.processRequest(request)
        .flatMap(respond(request, _))

    private def respond(request: ClusterWatchRequest, confirmed: Checked[Confirmed]): IO[Unit] =
      nodeApi.executeClusterWatchingCommand:
        ClusterWatchConfirm(
          request.requestId, clusterWatchId, clusterWatchRunId,
          manualConfirmer = confirmed.toOption.flatMap(_.manualConfirmer),
          problem = confirmed.left.toOption)
      .rightAs(())
      .handleProblemWith:
        case problem @ ClusterWatchRequestDoesNotMatchProblem =>
          // Already confirmed by this or another ClusterWatch
          IO(logger.info(s"❓$nodeApi $problem"))
        case problem =>
          IO(logger.warn(s"❓$nodeApi $problem"))
      .handleError: t =>
        logger.error(s"$nodeApi ${t.toStringWithCauses}", t.nullIfNoStackTrace)

  end WatchedNode


object ClusterWatchService:
  private val logger = Logger[this.type]

  def programResource(conf: ClusterWatchConf): ResourceIO[ClusterWatchService] =
    import conf.{clusterNodeAdmissions, config, sslContextProvider}
    for
      given ActorSystem <- actorSystemResource(name = "ClusterWatch", config)
      _ <- MinimumWebServer.service(conf)
      service <-
        service(
          conf.clusterWatchId,
          apisResource = clusterNodeAdmissions.traverse: admission =>
            HttpClusterNodeApi.resource(admission, sslContextProvider, uriPrefix = "controller"),
          config,
          requireFailoverConfirmation = conf.requireFailoverConfirmation)
    yield
      service

  def service(
    clusterWatchId: ClusterWatchId,
    apisResource: ResourceIO[Nel[HttpClusterNodeApi]],
    config: Config,
    label: String = "",
    onClusterStateChanged: HasNodes => Unit = _ => (),
    onNodeLossEventConfirmRequired: OnNodeLossEventConfirmRequired = _ => IO.unit,
    requireFailoverConfirmation: Boolean)
  : ResourceIO[ClusterWatchService] =
    for
      nodeApis <- apisResource
      service <-
        val config_ = config.withFallback(defaultConfig)
        Service:
          new ClusterWatchService(
            clusterWatchId,
            nodeApis,
            label = label,
            keepAlive = config_.finiteDuration("js7.web.client.keep-alive").orThrow,
            retryDelays =
              config_.nonEmptyFiniteDurations("js7.journal.cluster.watch.retry-delays").orThrow,
            onClusterStateChanged,
            requireFailoverConfirmation = requireFailoverConfirmation,
            onNodeLossEventConfirmRequired)
    yield
      service
