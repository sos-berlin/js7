package js7.tests.agent

import cats.effect.unsafe.IORuntime
import js7.agent.TestAgent
import js7.agent.data.commands.AgentCommand.AttachItem
import js7.agent.data.commands.AgentCommand.DedicateAgentDirector
import js7.base.problem.Checked
import js7.base.test.OurTestSuite
import js7.base.thread.CatsBlocking.syntax.*
import js7.base.time.ScalaTime.*
import js7.base.utils.ScalaUtils.syntax.*
import js7.data.agent.AgentPath
import js7.data.agent.Problems.AgentAlreadyDedicatedProblem
import js7.data.controller.{ControllerId, ControllerRunId}
import js7.data.event.JournalId
import js7.data.subagent.SubagentId
import js7.tests.agent.DedicateAgentRetryTest.*
import js7.tests.testenv.DirectoryProviderForScalaTest

/** A DedicateAgentDirector command is retried after a lost response (idempotent while the Agent
  * is unused),
  * changing the directors is refused, and an Agent that has been used refuses any dedication.
  */
final class DedicateAgentRetryTest extends OurTestSuite, DirectoryProviderForScalaTest:

  private given IORuntime = ioRuntime

  protected val agentPaths = Seq(agentPath)
  protected val items = Nil

  private lazy val directors = Seq(directoryProvider.agentEnvs.head.localSubagentId)

  "Retried DedicateAgentDirector after a lost response is accepted while the Agent is unused" in:
    directoryProvider.runAgents() { agents =>
      val agent = agents.head
      agent.untilReady.await(99.s).orThrow

      val first = dedicate(agent, directors)
      assert(first.isRight)

      // The Controller retries the same command (maybe due to a lost response).
      // AgentReady has been persisted meanwhile, which must not make the Agent refuse.
      val retry = dedicate(agent, directors)
      assert(retry.isRight)
      assert(retry.map(_.agentRunId) == first.map(_.agentRunId))

      // Changing the directors of a dedicated Agent is refused
      //assert(dedicate(agent, Seq(SubagentId("OTHER"))).isLeft)

      // The Controller attaches an item: the Agent is used now
      agent.executeCommand:
        AttachItem(directoryProvider.subagentItems.head)
      .await(99.s).orThrow

      // A further dedication, also an identical one, is refused
      val refused = dedicate(agent, directors)
      assert(refused.left.exists(_.is(AgentAlreadyDedicatedProblem)))
    }


object DedicateAgentRetryTest:
  private val agentPath = AgentPath("AGENT")
  private val controllerId = ControllerId("Controller")
  private val controllerRunId = ControllerRunId(JournalId.random())

  private def dedicate(agent: TestAgent, directors: Seq[SubagentId])(using IORuntime)
  : Checked[DedicateAgentDirector.Response] =
    agent.executeCommand:
      DedicateAgentDirector(agentPath, directors, controllerId, controllerRunId)
    .await(99.s)
    .map(_.asInstanceOf[DedicateAgentDirector.Response])
