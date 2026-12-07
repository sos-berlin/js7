package js7.core.command

import js7.base.auth.Permission
import js7.common.pekkohttp.StandardDirectives.requestSource
import js7.common.pekkohttp.web.session.RouteProvider
import org.apache.pekko.http.scaladsl.server.{Directive1, Route}

trait CommandMetaRouteProvider extends RouteProvider:

  /** The CommandMeta for a command, requiring the `requiredPermissions`.
    *
    * The user is the authorized user of the current request.
    * The client's version is the one told by Login.
    *
    * A Session (established by Login) is optional, for example for `curl -u`.
    * Without a Session, the client's version is unknown (None).
    */
  protected final def commandMeta(requiredPermissions: Set[Permission])
  : Directive1[CommandMeta] =
    new Directive1[CommandMeta]:
      def tapply(inner: Tuple1[CommandMeta] => Route) =
        maybeSession(requiredPermissions): (user, maybeSession) =>
          requestSource: source =>
            inner(Tuple1(CommandMeta(user, source, maybeSession.flatMap(_.clientVersion))))
