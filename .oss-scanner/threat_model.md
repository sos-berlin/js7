<!-- threat_model.md for sos-berlin/js7. Free text; the scanner reads it before it starts. -->
# Threat model — JS7 JobScheduler

## What this project does
JS7 is a job scheduler written in Scala 3 (JVM). A **Controller** orchestrates workflows and orders
and persists its state in a journal. **Agents** and **Subagents** execute jobs as operating-system
processes (or JVM jobs) on behalf of the Controller. A **Proxy** and the Java API
(`js7-proxy`, `js7-data-for-java`, `js7-launcher-for-java`) give other applications access to the
Controller. The web servers use Pekko HTTP and expose a JSON/HTTP API.

## Where untrusted input enters
- **HTTP(S) API** of Controller, Agent and Subagent (`js7-common`, `js7-common-http`,
  `js7-controller`, `js7-agent`, `js7-subagent`): request routing, JSON decoding,
  `GateKeeper` authentication and authorization, `SessionRegister` session tokens,
  HTTPS client-certificate authentication (`js7.web.server.auth.https-client-authentication`).
- **Signed objects**: workflows, job resources and similar objects are X.500-signed or PGP-signed
  (`js7-service-pgp`) and verified against `js7.configuration.trusted-signature-keys`
  before an Agent executes them.
- **Cluster and journal traffic** between primary Controller, backup Controller and Agents,
  plus the journal and snapshot files on disk.
- **Order data and job arguments** (variables, `$`-expressions) supplied by API users.
- **Configuration files** (HOCON, `private.conf`) are operator-controlled, not attacker-controlled.

## Trust assumptions
- Defaults are secure: mutual TLS is required, `public`, `get-is-public` and `loopback-is-public`
  are off. Deployments that switch these on, or that run without HTTPS, accept that risk.
  A report that only shows insecure behaviour after enabling such an option is **not a vulnerability**.
- Anyone who can edit configuration, `private.conf`, keystores, or the journal directory on the
  server's file system is already an administrator. File-system access is out of scope.
- A user holding the permission to add/sign workflows is trusted to run code on Agents, within the
  limits of the signature check. That is by design, not remote code execution.
- Subagents and Controllers authenticate each other; a peer holding valid credentials is trusted
  for the operations its role allows.

## What counts as a vulnerability (and its severity)
- **Critical:** unauthenticated remote code execution, or authentication/authorization bypass that
  lets an unauthenticated client reach protected API endpoints, add orders, or run jobs.
- **Critical:** bypass of the X.500 or PGP signature check, so an Agent executes an unsigned or
  attacker-modified workflow, job script or job resource.
- **High:** privilege escalation from a low-privilege authenticated user (for example read-only)
  to operations needing higher permissions (order cancel/add, workflow change, Agent control).
  Session token theft, fixation or prediction. Mutual-TLS or certificate-subject
  mismatch that lets one principal act as another.
- **High:** command or argument injection into launched job processes from order data or
  variables that the operator would reasonably treat as data. Path traversal that reads or
  writes files outside intended directories through the API.
- **Medium:** denial of service by an *authenticated* client with a small request,
  information disclosure of secrets (passwords, keys) in API responses or logs,
  weak handling of malformed JSON or HTTP input that crashes a server component.
- **Low / usually out of scope:** unauthenticated denial of service that needs large traffic
  volume (rate limiting is the reverse proxy's job), missing hardening headers,
  verbose error messages without secrets, timing differences below practical exploitability.
- Memory-safety issues are unlikely (JVM); report only if a concrete exploit path exists.
- Reports without a demonstrated, reproducible attack against a default-configured server are
  capped at **medium**.

## Components that matter most
1. `js7-common` (`GateKeeper`, `SessionRegister`, `PekkoWebServer`) and `js7-base` (HTTPS, TLS, crypto).
2. `js7-service-pgp` and signature-verification code in `js7-data`/`js7-core`.
3. `js7-controller`, `js7-agent`, `js7-subagent` web routes.
4. `js7-launcher` (process start, environment and argument handling).
5. `js7-journal`, `js7-cluster` (integrity of persisted and replicated state).

## Out of scope
- `js7-tests`, `js7-tester`, `js7-benchmark`, `js7-license-fake`, `build-with-docker/`, test
  fixtures and test keys. The sample keys and passwords under `js7-docker/` are demo material.
- Vulnerabilities in third-party dependencies unless JS7's own use makes them exploitable.
- Attacks requiring root or the same OS user as the JS7 process.
- Windows-only launcher code (`js7-launcher-for-windows`) cannot be built or exercised in the scan
  environment; audit it by reading only.

## How to exercise it
The build (see the Dockerfile) runs `sbt Test/compile`, so all dependencies are cached and the
sources compile offline. Run sbt with `-batch`. Single test
classes, for example `sbt "js7-common/testOnly js7.common.pekkohttp.web.auth.GateKeeperTest"`,
work offline. The full `js7-tests` suite is slow and timing-sensitive; prefer targeted tests.
