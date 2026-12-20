package js7.controller.web.controller.api

import cats.effect.IO
import js7.base.BuildInfo
import js7.base.problem.Checked
import js7.base.system.SystemInformations.systemInformation
import js7.base.system.startup.StartUp
import js7.base.time.ScalaTime.*
import js7.common.system.JavaInformations.javaInformation
import js7.data.controller.{ControllerId, ControllerOverview, ControllerState}
import scala.concurrent.duration.Deadline

transparent trait OverviewProvider:

  protected def controllerId: ControllerId
  protected def controllerState: IO[Checked[ControllerState]]
  protected def totalRunningSince: Deadline

  protected final def getOverview: IO[ControllerOverview] =
    for checkedControllerState <- controllerState yield
      js7.data.controller.ControllerOverview(
        id = controllerId,
        version = BuildInfo.prettyVersion,
        buildId = BuildInfo.buildId,
        initiallyStartedAt = checkedControllerState.toOption
          .map(_.controllerMetaState.initiallyStartedAt),
        startedAt = StartUp.startedAt,
        totalRunningTime = totalRunningSince.elapsed.roundUpToNext(1.ms),
        orderCount = checkedControllerState.toOption.map(_.idToOrder.size),
        system = systemInformation(),
        java = javaInformation())
