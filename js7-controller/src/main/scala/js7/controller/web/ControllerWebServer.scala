package js7.controller.web

import cats.effect.unsafe.IORuntime
import cats.effect.{IO, ResourceIO}
import js7.base.auth.{AgentDirectorForwardPermission, SimpleUser, UpdateItemPermission}
import js7.base.io.https.SSLContextProvider
import js7.base.log.reader.LogDirectoryIndex
import js7.cluster.ClusterNode
import js7.common.pekkohttp.web.PekkoWebServer
import js7.common.pekkohttp.web.auth.GateKeeper
import js7.common.pekkohttp.web.data.WebServerBinding
import js7.common.pekkohttp.web.session.{SessionRegister, SimpleSession}
import js7.controller.command.ControllerCommandExecutor
import js7.controller.configuration.ControllerConfiguration
import js7.controller.item.ItemUpdater
import js7.data.controller.ControllerState
import js7.journal.watch.FileEventWatch
import org.apache.pekko.actor.ActorSystem
import scala.concurrent.duration.Deadline

object ControllerWebServer:

  def resource(
    commandExecutor: ControllerCommandExecutor,
    itemUpdater: ItemUpdater,
    clusterNode: ClusterNode[ControllerState],
    totalRunningSince: Deadline,
    eventWatch: FileEventWatch,
    conf: ControllerConfiguration,
    sslContextProvider: SSLContextProvider,
    sessionRegister: SessionRegister[SimpleSession],
    logDirectoryIndex: LogDirectoryIndex)(
    implicit actorSystem_ : ActorSystem, ioRuntime: IORuntime)
  : ResourceIO[ControllerWebServer] =
    import conf.config
    val gateKeeperConf =
      GateKeeper.Configuration.fromConfig(config, SimpleUser.apply,
        Set(UpdateItemPermission, AgentDirectorForwardPermission))

    PekkoWebServer.service(conf.webServerBindings, sslContextProvider, conf.config): routeBinding =>
      new PekkoWebServer.BoundRoute:
        val serviceName = "Controller"

        def startupSecurityHint(binding: WebServerBinding) =
          gateKeeperConf.secureStateString(binding)

        def webServerRoute =
          IO.pure(
            new ControllerRoute(
              routeBinding,
              conf,
              commandExecutor,
              itemUpdater,
              clusterNode,
              totalRunningSince,
              sessionRegister,
              eventWatch,
              gateKeeperConf,
              logDirectoryIndex,
            ).webServerRoute)

        override def toString = "Controller web services"
