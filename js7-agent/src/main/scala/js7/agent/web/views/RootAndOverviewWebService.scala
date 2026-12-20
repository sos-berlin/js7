package js7.agent.web.views

import cats.effect.unsafe.IORuntime
import io.circe.Json
import io.circe.syntax.EncoderOps
import js7.agent.data.views.AgentOverview
import js7.agent.web.common.AgentRouteProvider
import js7.base.BuildInfo
import js7.base.auth.ValidUserPermission
import js7.base.system.SystemInformations.systemInformation
import js7.base.system.startup.StartUp
import js7.common.pekkohttp.CirceJsonSupport.*
import js7.common.system.JavaInformations.javaInformation
import js7.data.subagent.SubagentId
import org.apache.pekko.http.scaladsl.model.headers.CacheDirectives.`max-age`
import org.apache.pekko.http.scaladsl.model.headers.`Cache-Control`
import org.apache.pekko.http.scaladsl.server.Directives.*
import org.apache.pekko.http.scaladsl.server.Route

/**
 * @author Joacim Zschimmer
 */
trait RootAndOverviewWebService extends AgentRouteProvider:

  protected def ownSubagentId: Option[SubagentId]

  // Overridable for testing
  protected def agentOverview(): AgentOverview =
    AgentOverview(
      startedAt = StartUp.startedAt,
      version = BuildInfo.prettyVersion,
      buildId = BuildInfo.buildId,
      system = systemInformation(),
      java = javaInformation())

  private given IORuntime = ioRuntime

  /** Returns the AgentOverview only to authenticated users, otherwise the minimum information. */
  protected final lazy val apiRootRoute: Route =
    pathEnd:
      seal:
        get:
          respondWithHeader(`Cache-Control`(`max-age`(0))):
            // Without required permissions, Anonymous is allowed (GET only)
            authorizedUser(Set.empty): user =>
              if user.hasPermission(ValidUserPermission) then
                complete:
                  agentOverview()
              else
                complete:
                  ownSubagentId.fold(Json.obj()): subagentId =>
                    Json.obj("subagentId" -> subagentId.asJson)

  protected final lazy val overviewRoute: Route =
    pathEnd:
      seal:
        get:
          respondWithHeader(`Cache-Control`(`max-age`(0))):
            authorizedUser(ValidUserPermission): _ =>
              complete:
                agentOverview()
