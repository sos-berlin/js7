package js7.controller.web.controller.api

import cats.effect.{Deferred, IO}
import io.circe.Json
import js7.base.BuildInfo
import js7.base.auth.UserId
import js7.base.circeutils.CirceUtils.JsonStringInterpolator
import js7.base.configutils.Configs.*
import js7.base.system.startup.StartUp
import js7.base.test.OurTestSuite
import js7.base.time.TimestampForTests.ts
import js7.base.time.Timezone
import js7.common.pekkohttp.CirceJsonSupport.jsonUnmarshaller
import js7.common.pekkohttp.PekkoHttpServerUtils.pathSegment
import js7.controller.web.controller.api.test.RouteTester
import js7.data.cluster.ClusterState
import js7.data.controller.{ControllerId, ControllerMetaState, ControllerOverview, ControllerState}
import js7.data.event.{EventId, JournalState, SnapshotableState}
import org.apache.pekko.http.scaladsl.model.MediaTypes.`application/json`
import org.apache.pekko.http.scaladsl.model.StatusCodes.OK
import org.apache.pekko.http.scaladsl.model.headers.{Accept, BasicHttpCredentials}
import org.apache.pekko.http.scaladsl.server.Route
import org.scalatest.Assertion
import scala.concurrent.duration.*
import scala.concurrent.duration.Deadline.now

/**
  * Without authentication, only the controllerId is returned.
  * @author Joacim Zschimmer
  */
final class ApiRootRouteTest extends OurTestSuite, RouteTester, ApiRootRoute:

  protected val controllerId = ControllerId("TEST-CONTROLLER")
  protected val whenShuttingDown = Deferred.unsafe

  override protected def loopbackIsPublic = false

  override protected def authConfig = config"""
    js7.auth.users.USER.password = "plain:PASSWORD"
    """

  protected def controllerState = IO.pure(Right(ControllerState.empty.copy(
    eventId = EventId(1001),
    standards = SnapshotableState.Standards(
      JournalState(Map(UserId("A") -> EventId(1000))),
      ClusterState.Empty),
    controllerMetaState = ControllerMetaState(
      ControllerId("CONTROLLER-ID"),
      ts"2019-05-24T12:00:00Z",
      Timezone("Europe/Berlin")))))

  protected def totalRunningSince = now - 1.hour

  private def route: Route =
    pathSegment("api"):
      apiRootRoute

  "/api without authentication returns only controllerId" in:
    // TODO Should require authentication, too
    Get("/api") ~> Accept(`application/json`) ~> route ~> check:
      assert:
        status == OK &&
          responseAs[Json] == json"""{ "controllerId": "TEST-CONTROLLER" }"""

  "/api with authentication returns ControllerOverview" in :
    Get("/api") ~> Accept(`application/json`) ~>
      addCredentials(BasicHttpCredentials("USER", "PASSWORD")) ~> route ~>
      check:
        assertIsExpectedOverview(responseAs[ControllerOverview])

  private def assertIsExpectedOverview(overview: ControllerOverview): Assertion =
    assert(overview.id == controllerId)
    assert(overview.version == BuildInfo.prettyVersion)
    assert(overview.buildId == BuildInfo.buildId)
    assert(overview.java.systemProperties("java.version") == sys.props("java.version"))
    assert(overview.initiallyStartedAt == Some(ts"2019-05-24T12:00:00Z"))
    assert(overview.startedAt == StartUp.startedAt)
    assert(overview.totalRunningTime >= 1.hour && overview.totalRunningTime <= 1.hour + 1.minute)
    assert(overview.orderCount == Some(0))
