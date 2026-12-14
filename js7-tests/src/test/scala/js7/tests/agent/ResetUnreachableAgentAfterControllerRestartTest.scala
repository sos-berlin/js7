package js7.tests.agent

import cats.effect.unsafe.IORuntime
import java.net.{InetAddress, InetSocketAddress, ServerSocket, Socket}
import java.util.concurrent.ConcurrentHashMap
import js7.agent.TestAgent
import js7.base.configutils.Configs.HoconStringInterpolator
import js7.base.log.Logger
import js7.base.problem.Checked.*
import js7.base.test.OurTestSuite
import js7.base.thread.CatsBlocking.syntax.*
import js7.base.thread.Futures.implicits.SuccessFuture
import js7.base.time.ScalaTime.*
import js7.base.utils.CatsUtils.syntax.RichResource
import js7.base.utils.ScalaUtils.syntax.RichThrowable
import js7.base.web.Uri
import js7.common.utils.FreeTcpPortFinder.findFreeTcpPorts
import js7.data.agent.AgentRefStateEvent.{AgentDedicated, AgentReset}
import js7.data.agent.{AgentPath, AgentRef}
import js7.data.controller.ControllerCommand.{CancelOrders, ResetAgent}
import js7.data.order.OrderEvent.OrderStdoutWritten
import js7.data.order.{FreshOrder, OrderId}
import js7.data.subagent.SubagentItem
import js7.data.workflow.{Workflow, WorkflowPath}
import js7.journal.file.JournalFiles.extensions.*
import js7.tests.agent.ResetUnreachableAgentAfterControllerRestartTest.*
import js7.tests.jobs.SemaphoreJob
import js7.tests.testenv.DirectoryProvider.toLocalSubagentId
import js7.tests.testenv.DirectoryProviderForScalaTest
import scala.concurrent.{Await, ExecutionContext, TimeoutException}
import scala.util.control.NonFatal

/** ResetAgent for an unreachable Agent, after the Controller has been restarted.
  *
  * The restarted Controller has not yet reached the Agent, so its AgentDriver has no
  * DirectorDriver (which is started only when a Director is reachable).
  * Thus, ResetAgent does not send anything to the Agent, but the Controller journals
  * AgentReset nevertheless.
  * When the Agent is reachable again, the Controller dedicates it again. The Agent accepts
  * the DedicateAgentDirector command as idempotent, because the ControllerRunId has not
  * changed (the Controller keeps it across restarts), and returns its old AgentRunId and
  * its current EventId.
  * The Agent still has its old journal and its order, unknown to the Controller.
  * The Controller must survive the following events of the old order.
  *
  * <h3>How a tester reproduces the Controller crash</h3>
  * Prerequisites: a standalone Agent, a Controller, and a workflow with a job that runs long
  * enough (like `sleep 300`) to still be running when the network is restored.
  * The order must be added with `deleteWhenTerminated = true`
  * (otherwise, delete the order after cancelling it).
  * <ol>
  *   <li>Start the order and wait until the job runs on the Agent and writes to its stdout.
  *   <li>Isolate the Agent from the Controller at network level, for example with a firewall
  *     rule that blocks the Agent's port. The Agent and its job keep running. Do not stop the
  *     Agent.
  *   <li>Restart the Controller while the Agent is still unreachable. The restarted Controller
  *     has never reached the Agent since its start.
  *     This restart must happen before ResetAgent. Without the restart, the Controller would
  *     keep the AgentRef in Resetting state and deliver the Reset first when the Agent is
  *     reachable again, and no crash would occur.
  *   <li>Execute ResetAgent for the Agent. The command is accepted. The Controller detaches the
  *     order forcibly with outcome Disrupted(AgentReset) and journals AgentReset.
  *     Nothing is delivered to the Agent, because it is still unreachable.
  *   <li>Cancel the order with CancelOrders. Because of `deleteWhenTerminated`, the order is
  *     deleted, and the Controller no longer knows its OrderId.
  *   <li>Restore the network to the Agent. The Controller dedicates the Agent, which still has
  *     its old journal and its running job, and returns its old AgentRunId.
  *   <li>The Agent emits its next event for the deleted order: OrderStdoutWritten if the job
  *     still writes to stdout, or OrderProcessed when the job finishes. The Controller crashes.
  *     The log shows OneForOneStrategy with "UnknownKey: No such OrderId".
  * </ol>
  * The crash does not depend on timing: the Agent's event may come seconds or hours after
  * the coupling. The Controller's event stream starts at the Agent's current EventId, and
  * the first event of the deleted order crashes the Controller.
  * <p>
  * In this test, a TcpProxy simulates the network isolation, and a SemaphoreJob replaces the
  * long-running job. The test fails with "Controller terminated" when the crash is reproduced.
  */
final class ResetUnreachableAgentAfterControllerRestartTest
  extends OurTestSuite, DirectoryProviderForScalaTest:

  private given IORuntime = ioRuntime
  private given ExecutionContext = ioRuntime.compute

  override protected val agentConfig = config"""
    js7.job.execution.signed-script-injection-allowed = yes
    """

  protected val agentPaths = Nil

  private lazy val ports = findFreeTcpPorts(2)
  private lazy val agentProxyPort = ports(0)
  private lazy val agentPort = ports(1)

  /** The Controller reaches the Agent only via the proxy. */
  private lazy val subagentItem =
    SubagentItem(subagentId, agentPath, Uri(s"http://127.0.0.1:$agentProxyPort"))

  /** The Agent listens behind the proxy. */
  private lazy val directorSubagentItem =
    subagentItem.copy(uri = Uri(s"http://127.0.0.1:$agentPort"))

  protected lazy val items = Seq(AgentRef(agentPath, Seq(subagentId)), subagentItem, workflow)

  "ResetAgent for an unreachable Agent after Controller restart, then the network is restored" in:
    val agentProxy = TcpProxy(agentProxyPort, agentPort)
    val directorEnvAllocated = directoryProvider.directorEnvResource(directorSubagentItem)
      .toAllocated.await(99.s)
    val directorEnv = directorEnvAllocated.allocatedThing
    try
      val agent = TestAgent(directorEnv.directorResource.toAllocated.await(99.s))
      try
        val orderId = OrderId("🔶")
        directoryProvider.runController(): controller =>
          controller.api.addOrder:
            FreshOrder(orderId, workflow.path, deleteWhenTerminated = true)
          .await(99.s).orThrow
          controller.await[OrderStdoutWritten](_.key == orderId)

          // The Agent is isolated from the network. It and its job keep running.
          agentProxy.isolate()

        // The Controller restarts while the Agent is still unreachable
        directoryProvider.runController(): controller =>
          // The user resets the unreachable Agent.
          // The Agent does not receive the Reset, but the Controller journals AgentReset.
          val beforeResetEventId = controller.lastAddedEventId
          controller.execCmd:
            ResetAgent(agentPath)
          controller.await[AgentReset](after = beforeResetEventId)
          assert(directorEnv.journalLocation.listJournalFiles.nonEmpty)

          controller.execCmd:
            CancelOrders(Seq(orderId))

          // The network is restored. The Agent still runs with its old journal and its order.
          agentProxy.reconnect()

          // Before the fix, the existent Agent allowed to be dedicated again.
          // This is no longer the case.
          intercept[TimeoutException]:
            controller.await[AgentDedicated](after = beforeResetEventId, timeout = 3.s)

          // The old order of the Agent may now finish
          sleep(3.s)
          ASemaphoreJob.continue()

          // The Controller must not terminate
          try
            val termination = controller.terminated.await(10.s)
            fail(s"Controller terminated: $termination")
          catch case _: java.util.concurrent.TimeoutException =>
            succeed
      finally
        killQuietly(agent)
    finally
      agentProxy.close()
      directorEnvAllocated.release.await(99.s)


object ResetUnreachableAgentAfterControllerRestartTest:
  private val logger = Logger[this.type]
  private val agentPath = AgentPath("AGENT")
  private val subagentId = toLocalSubagentId(agentPath)

  private val workflow = Workflow(
    WorkflowPath("MY-WORKFLOW") ~ "INITIAL",
    Seq(
      ASemaphoreJob.execute(agentPath)))

  final class ASemaphoreJob extends SemaphoreJob(ASemaphoreJob)
  object ASemaphoreJob extends SemaphoreJob.Companion[ASemaphoreJob]

  /** Does not wait longer than 3s, because a stuck termination is not cancelable. */
  private def killQuietly(agent: TestAgent)(using IORuntime): Unit =
    try Await.result(agent.kill.unsafeToFuture(), 3.s)
    catch case NonFatal(t) =>
      logger.warn(s"$agent kill: ${t.toStringWithCauses}")

  private val localhost = InetAddress.getByName("127.0.0.1")

  /** Forwards TCP connections from `port` to `targetPort`, like a network connection.
    *
    * `isolate` breaks all connections and rejects new ones, like a network isolation. */
  private final class TcpProxy(port: Int, targetPort: Int) extends AutoCloseable:
    private val serverSocket = new ServerSocket()
    serverSocket.setReuseAddress(true)
    serverSocket.bind(new InetSocketAddress(localhost, port))

    private val sockets = ConcurrentHashMap.newKeySet[Socket]()
    @volatile private var isolated = false
    @volatile private var closed = false

    startThread(s"TcpProxy-$port-accept"):
      while !closed do
        try
          val client = serverSocket.accept()
          if isolated then
            closeQuietly(client)
          else
            try
              val target = new Socket(localhost, targetPort)
              sockets.add(client)
              sockets.add(target)
              pump(client, target)
              pump(target, client)
            catch case NonFatal(t) =>
              closeQuietly(client)
              logger.debug(s"TcpProxy $port: ${t.toStringWithCauses}")
        catch case NonFatal(t) =>
          if !closed then logger.debug(s"TcpProxy $port: ${t.toStringWithCauses}")

    private def pump(from: Socket, to: Socket): Unit =
      startThread(s"TcpProxy-$port-pump"):
        try
          val in = from.getInputStream
          val out = to.getOutputStream
          val buffer = new Array[Byte](8192)
          var n = in.read(buffer)
          while n >= 0 do
            out.write(buffer, 0, n)
            out.flush()
            n = in.read(buffer)
        catch case NonFatal(_) => ()
        finally
          closeQuietly(from)
          closeQuietly(to)

    def isolate(): Unit =
      logger.info(s"💥 Network isolation of port $port 💥")
      isolated = true
      closeConnections()

    def reconnect(): Unit =
      logger.info(s"Network connection of port $port is restored")
      isolated = false

    def close(): Unit =
      closed = true
      closeQuietly(serverSocket)
      closeConnections()

    private def closeConnections(): Unit =
      sockets.forEach(closeQuietly)
      sockets.clear()

    private def closeQuietly(closeable: AutoCloseable): Unit =
      sockets.remove(closeable)
      try closeable.close()
      catch case NonFatal(_) => ()

    private def startThread(name: String)(body: => Unit): Unit =
      val thread = new Thread((() => body): Runnable, name)
      thread.setDaemon(true)
      thread.start()
