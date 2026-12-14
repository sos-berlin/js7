package js7.tests.agent

import js7.base.configutils.Configs.HoconStringInterpolator
import js7.base.test.OurTestSuite
import js7.base.thread.CatsBlocking.syntax.await
import js7.base.thread.Futures.implicits.SuccessFuture
import js7.base.time.ScalaTime.*
import js7.common.auth.SecretStringGenerator
import js7.data.agent.{AgentPath, AgentRefState}
import js7.data.agent.AgentRefStateEvent.{AgentDedicated, AgentReady, AgentReset, AgentResetStarted}
import js7.data.controller.ControllerCommand.ResetAgent
import js7.data.delegate.DelegateCouplingState
import js7.data.order.OrderEvent.OrderStdoutWritten
import js7.data.order.OrderId
import js7.data.workflow.{Workflow, WorkflowPath}
import js7.tester.ScalaTestUtils.awaitAndAssert
import js7.tests.agent.ResetAgentNotReachingAgentTest.*
import js7.tests.jobs.SemaphoreJob
import js7.tests.testenv.ControllerAgentForScalaTest

/** ResetAgent(force) with an Agent that does not execute the Reset command.
  * The ResetAgent command is accepted, but the AgentRef stays in Resetting state (JS-2216).
  *
  * 🔶 See [[ResetUnreachableAgentAfterControllerRestartTest]] for a better test.
  */
final class ResetAgentNotReachingAgentTest extends OurTestSuite, ControllerAgentForScalaTest:

  private final val simulateResetNotReachingAgentKey =
    "js7.TEST." + SecretStringGenerator.randomString()

  override protected def controllerConfig = config"""
    js7.auth.users.TEST-USER.permissions = [ UpdateItem ]
    # Shorten the wait for the Agent's missing response to Reset (default is 60s)
    pekko.http.client.idle-timeout = 3s
    js7.web.client.keep-alive = 1s # below idle-timeout
    """

  override protected def agentConfig = config"""
    js7.job.execution.signed-script-injection-allowed = on
    js7.agent.TEST-SIMULATE-RESET-NOT-REACHING-AGENT = "$simulateResetNotReachingAgentKey"
    """.withFallback(super.agentConfig)

  protected def agentPaths = Seq(agentPath)
  protected def items = Nil

  "ResetAgent with unreachable Agent: Controller resets Agent before dedicating it" in:
    controller.resetLastWatchedEventId()
    val orderId = OrderId("BLOCKED")
    val workflow = updateItem:
      Workflow(WorkflowPath("WORKFLOW"), Seq(
        TestJob.execute(agentPath)))
    addOrder(orderId, workflow.path)
    controller.awaitNextKey[OrderStdoutWritten](orderId)

    // The Agent does not execute the Reset command (see AgentCommandExecutor)
    sys.props(simulateResetNotReachingAgentKey) = "true"
    try
      // The Controller accepts the command, despite the failed AgentCommand.Reset (JS-2216).
      // The Reset is delayed: the AgentRef stays in Resetting state, no AgentReset is emitted.
      execCmd:
        ResetAgent(agentPath, force = true)
      controller.awaitNextKey[AgentResetStarted](agentPath)
      awaitAndAssert:
        controllerState.keyTo(AgentRefState)(agentPath).couplingState ==
          DelegateCouplingState.Resetting(force = true)
    finally
      sys.props.remove(simulateResetNotReachingAgentKey)

    controller.awaitNext[AgentReset]()

    // TestAgent releases its web server only when untilTerminated is called.
    // Until then, the terminated Agent responds AgentIsShuttingDown.
    agent.untilTerminated.await(99.s)

    // Like the start script after ProgramTermination.Restart, start the Agent again
    val restartedAgent = directoryProvider.startAgent(agentPath).await(99.s)
    try
      controller.awaitNext[AgentDedicated]()
      controller.awaitNext[AgentReady]()

      // The Controller must not terminate (as in previous version)
      try
        val termination = controller.terminated.await(3.s)
        fail(s"Controller terminated: $termination")
      catch case _: java.util.concurrent.TimeoutException =>
        // The Controller keeps running
        succeed
    finally
      restartedAgent.terminate().await(99.s)


object ResetAgentNotReachingAgentTest:
  private val agentPath = AgentPath("AGENT")

  final class TestJob extends SemaphoreJob(TestJob)
  private object TestJob extends SemaphoreJob.Companion[TestJob]
