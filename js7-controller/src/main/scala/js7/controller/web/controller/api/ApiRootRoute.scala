package js7.controller.web.controller.api

import cats.effect.IO
import cats.effect.unsafe.IORuntime
import io.circe.Json
import io.circe.syntax.*
import js7.base.auth.ValidUserPermission
import js7.base.problem.Checked
import js7.common.pekkohttp.CirceJsonSupport.*
import js7.common.pekkohttp.PekkoHttpServerUtils.completeIO
import js7.controller.web.common.ControllerRouteProvider
import js7.data.controller.{ControllerId, ControllerOverview, ControllerState}
import org.apache.pekko.http.scaladsl.server.Directives.*
import org.apache.pekko.http.scaladsl.server.Route
import scala.concurrent.duration.Deadline

/**
  * @author Joacim Zschimmer
  */
trait ApiRootRoute extends ControllerRouteProvider, OverviewProvider:

  protected def controllerId: ControllerId
  protected def controllerState: IO[Checked[ControllerState]]
  protected def totalRunningSince: Deadline

  private given IORuntime = ioRuntime

  final lazy val apiRootRoute: Route =
    pathEndOrSingleSlash:
      seal:
        get:
          // Without required permissions, Anonymous is allowed (GET only)
          authorizedUser(Set.empty): user =>
            if user.hasPermission(ValidUserPermission) then
              completeIO:
                getOverview
            else
              complete:
                Json.obj("controllerId" -> controllerId.asJson)
