package js7.data.session

import js7.base.auth.SessionToken
import js7.base.version.Version

final case class ServerInfo(sessionToken: SessionToken, js7Version: Version)
