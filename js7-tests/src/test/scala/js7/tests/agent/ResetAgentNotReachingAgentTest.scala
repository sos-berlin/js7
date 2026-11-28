package js7.tests.agent

import js7.base.configutils.Configs.HoconStringInterpolator
import js7.base.log.Logger
import js7.base.test.OurTestSuite
import js7.base.thread.Futures.implicits.SuccessFuture
import js7.base.time.ScalaTime.*
import js7.common.auth.SecretStringGenerator
import js7.data.agent.AgentPath
import js7.data.agent.AgentRefStateEvent.{AgentDedicated, AgentReset}
import js7.data.controller.ControllerCommand.ResetAgent
import js7.data.order.OrderEvent.{OrderProcessed, OrderStdoutWritten}
import js7.data.order.{OrderId, OrderOutcome}
import js7.data.workflow.{Workflow, WorkflowPath}
import js7.tests.agent.ResetAgentNotReachingAgentTest.*
import js7.tests.jobs.SemaphoreJob
import js7.tests.testenv.ControllerAgentForScalaTest

/** ResetAgent(force) with an Agent that does not receive the Reset command.
  * The Controller ignores the failed Reset and continues with the AgentRef reset.
  * The Agent still runs the Order. Its OrderProcessed event is inapplicable
  * for the Controller's failed Order, so the Controller crashes.
  */
final class ResetAgentNotReachingAgentTest extends OurTestSuite, ControllerAgentForScalaTest:

  private final val simulateResetNotReachingAgentKey =
    "js7.TEST." + SecretStringGenerator.randomString()

  override protected def controllerConfig = config"""
    js7.auth.users.TEST-USER.permissions = [ UpdateItem ]
    """

  override protected def agentConfig = config"""
    js7.job.execution.signed-script-injection-allowed = on
    js7.agent.TEST-SIMULATE-RESET-NOT-REACHING-AGENT = "$simulateResetNotReachingAgentKey"
    """.withFallback(super.agentConfig)

  protected def agentPaths = Seq(agentPath)
  protected def items = Nil

  "ResetAgent with unreachable Agent: Controller continues with AgentRef reset and crashes on OrderProcessed" in:
    val orderId = OrderId("BLOCKED")
    val workflow = updateItem:
      Workflow(WorkflowPath("WORKFLOW"), Seq(
        TestJob.execute(agentPath)))
    addOrder(orderId, workflow.path)
    eventWatch.awaitNextKey[OrderStdoutWritten](orderId)

    val beforeResetEventId = eventWatch.lastAddedEventId

    // The Agent does not execute the Reset command (see AgentCommandExecutor)
    sys.props(simulateResetNotReachingAgentKey) = "true"
    try
      execCmd:
        ResetAgent(agentPath, force = true)
      eventWatch.await[AgentReset](after = beforeResetEventId)
    finally
      sys.props.remove(simulateResetNotReachingAgentKey)

    eventWatch.await[AgentDedicated](after = beforeResetEventId)

    // Release the semaphore: the Agent reports OrderProcessed for the failed Order
    TestJob.continue()

    // The Agent completes the order
    val processed = agent.eventWatch.await[OrderProcessed](_.key == orderId)
    assert(processed.head.value.event == OrderProcessed(OrderOutcome.succeeded))

    // The Controller must not terminate
    try
      val termination = controller.terminated.await(10.s)
      fail(s"Controller terminated: $termination")
    catch case _: java.util.concurrent.TimeoutException =>
      // The Controller keeps running
      succeed


object ResetAgentNotReachingAgentTest:
  private val logger = Logger[this.type]
  private val agentPath = AgentPath("AGENT")

  final class TestJob extends SemaphoreJob(TestJob)
  private object TestJob extends SemaphoreJob.Companion[TestJob]
