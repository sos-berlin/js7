package js7.controller.web.controller.api

import js7.cluster.web.ClusterRoute
import js7.common.pekkohttp.StandardMarshallers.StatusCodeMarshaller
import js7.common.pekkohttp.web.session.SessionRoute
import js7.controller.web.common.ControllerRouteProvider
import js7.controller.web.controller.api.ApiRoute.*
import js7.controller.web.controller.api.order.OrderRoute
import js7.core.web.log.LogRoute
import js7.journal.web.JournalRoute
import org.apache.pekko.http.scaladsl.model.StatusCodes.NotFound
import org.apache.pekko.http.scaladsl.model.headers.CacheDirectives.{`max-age`, `no-cache`, `no-store`}
import org.apache.pekko.http.scaladsl.model.headers.`Cache-Control`
import org.apache.pekko.http.scaladsl.server.Directives.*
import org.apache.pekko.http.scaladsl.server.Route

/**
  * @author Joacim Zschimmer
  */
trait ApiRoute
extends ControllerRouteProvider,
  ApiRootRoute,
  EventRoute,
  JournalRoute,
  JournalInfoRoute,
  CommandRoute,
  OrderRoute,
  ItemRoute,
  AgentForwardRoute,
  SubagentForwardRoute,
  SnapshotRoute,
  SessionRoute,
  ClusterRoute,
  LogRoute,
  OverviewRoute:

  final val apiRoute: Route =
    seal:
      respondWithHeaders(StandardResponseHeaders):
        pathPrefix(Segment):
          case "journal"          => journalRoute
          case "journalInfo"      => journalInfoRoute
          case "event"            => eventRoute
          case "command"          => commandRoute
          case "cluster"          => clusterRoute
          case "order"            => orderRoute
          case "agent-forward"    => agentForwardRoute
          case "subagent-forward" => subagentForwardRoute
          case "snapshot"         => snapshotRoute
          case "session"          => sessionRoute
          case "item"             => itemRoute
          case "log"              => logRoute
          case "overview"         => overviewRoute
          case _ => complete(NotFound)
      ~
        pathEndOrSingleSlash:
          apiRootRoute

object ApiRoute:
  private val StandardResponseHeaders = Vector(
    `Cache-Control`(`max-age`(0), `no-store`, `no-cache`))
