package js7.cluster

import cats.instances.either.*
import cats.syntax.traverse.*
import com.typesafe.config.Config
import js7.base.configutils.Configs.*
import js7.base.problem.{Checked, Problem}
import js7.base.time.JavaTimeConverters.AsScalaDuration
import js7.base.time.ScalaTime.*
import js7.base.utils.CatsUtils.Nel
import js7.base.utils.DelayConf
import js7.base.web.Uri
import js7.common.http.configuration.{RecouplingStreamReaderConf, RecouplingStreamReaderConfs}
import js7.data.cluster.{ClusterSetting, ClusterTiming, ClusterWatchId}
import js7.data.node.{Js7ServerId, NodeId}
import js7.journal.configuration.JournalConf
import scala.jdk.CollectionConverters.*

final case class ClusterConf(
  journalConf: JournalConf,
  ownId: NodeId,
  isBackup: Boolean,
  maybeClusterSetting: Option[ClusterSetting],
  recouplingStreamReader: RecouplingStreamReaderConf,
  timing: ClusterTiming,
  clusterWatchUniquenessMemorySize: Int,
  testClusterWatchHearbeatLoss: Option[String] = None,
  testHeartbeatLossPropertyKey: Option[String] = None,
  testAckLossPropertyKey: Option[String] = None,
  testFailInhibitActivationWhileTrying: Option[String] = None,
  testDontHaltWhenPassiveLostRejected: Boolean = false,
  suppressFailover: Boolean = false,
  delayConf: DelayConf,
  config: Config):

  def isPrimary: Boolean =
    !isBackup

  def js7ServerId: Js7ServerId.Controller =
    if isBackup then
      Js7ServerId.Controller.Backup
    else
      Js7ServerId.Controller.Primary

  def peerServerId: Js7ServerId =
    if isBackup then
      Js7ServerId.Controller.Primary
    else
      Js7ServerId.Controller.Backup

  def isTestClusterWatchHeartbeatLoss: Boolean =
    testClusterWatchHearbeatLoss.flatMap(sys.props.get).fold(false)(_.toBoolean)

  def isTestHeartbeatLoss: Boolean =
    testHeartbeatLossPropertyKey.flatMap(sys.props.get).fold(false)(_.toBoolean)


object ClusterConf:
  val ClusterProductName = "js7.controller.cluster"

  def fromConfig(config: Config): Checked[ClusterConf] =
    val isBackup = config.getBoolean("js7.journal.cluster.node.is-backup")
    for
      maybeIdToUri <-
        val key = "js7.journal.cluster.nodes"
        if !config.hasPath(key) then
          Right(None)
        else if isBackup then
          Left(Problem(s"Backup cluster node must node have a '$key' configuration"))
        else
          config.getObject(key)
            .asScala
            .map: (k, v) =>
              v.unwrapped match
                case v: String => NodeId.checked(k).flatMap(id => Uri.checked(v).map(id -> _))
                case _ => Left(Problem(
                  "A cluster node URI is expected to be configured as a string"))
            .toVector
            .sequence
            .map(o => Some(o.toMap))
      nodeId = config.optionAs[NodeId]("js7.journal.cluster.node.id") getOrElse
        NodeId(if isBackup then "Backup" else "Primary")
      recouplingStreamReaderConf <- RecouplingStreamReaderConfs.fromConfig(config)
      timing <- ClusterTiming.fromConfig(config).checked
      clusterWatchId = config.optionAs[ClusterWatchId]("clusterWatchId")
      clusterWatchUniquenessMemorySize = config.getInt("js7.journal.cluster.watch.uniqueness-memory-size")
      testClusterWatchHearbeatLoss = config.optionAs[String]("js7.journal.cluster.TEST-CLUSTERWATCH-HEARTBEAT-LOSS")
      testHeartbeatLoss = config.optionAs[String]("js7.journal.cluster.TEST-HEARTBEAT-LOSS")
      testAckLoss = config.optionAs[String]("js7.journal.cluster.TEST-ACK-LOSS")
      testFailInhibitActivationWhileTrying = config.optionAs[String](
        "js7.journal.cluster.TEST-SIMULATE-INHIBIT-ACTIVATION")
      testDontHaltWhenPassiveLostRejected = config.getBoolean(
        "js7.journal.cluster.dont-halt-when-passive-lost-rejected", false)
      setting <- maybeIdToUri.traverse(ClusterSetting.checked(_, nodeId, timing, clusterWatchId))
      suppressFailover = config.getBoolean("js7.journal.cluster.suppress-failover")
      delayConf = DelayConf:
        Nel.fromList:
          config.getDurationList("js7.journal.cluster.retry-delays")
            .asScala.toList.map(_.toFiniteDuration)
        .getOrElse:
          Nel.one(1.s)
    yield
      new ClusterConf(
        JournalConf.fromConfig(config),
        nodeId,
        isBackup = isBackup,
        setting,
        recouplingStreamReaderConf.copy(
          timeout = Some(timing.heartbeat + (timing.heartbeatTimeout - timing.heartbeat) / 2)),
        timing,
        clusterWatchUniquenessMemorySize,
        testClusterWatchHearbeatLoss,
        testHeartbeatLoss,
        testAckLoss,
        testFailInhibitActivationWhileTrying,
        testDontHaltWhenPassiveLostRejected,
        suppressFailover,
        delayConf,
        config = config)
