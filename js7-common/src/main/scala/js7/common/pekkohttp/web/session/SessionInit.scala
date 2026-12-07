package js7.common.pekkohttp.web.session

import js7.base.auth.{SessionToken, SimpleUser}
import js7.base.time.Timestamp
import js7.base.version.Version
import scala.concurrent.duration.Deadline

final case class SessionInit(
  sessionToken: SessionToken,
  /** If isAnonymous, the Session's user may change later due to late authentication. */
  loginUser: SimpleUser,
  source: String,
  loggedInAt: Timestamp,
  private[session] until: Option[Deadline] = None,
  /** The client's version, as told by the Login command. */
  clientVersion: Option[Version] = None)
