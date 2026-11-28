package js7.tests.agent

import cats.effect.IO
import cats.effect.unsafe.IORuntime
import fs2.Stream
import java.nio.file.Files.delete
import js7.base.configutils.Configs.HoconStringInterpolator
import js7.base.io.file.FileUtils.syntax.*
import js7.base.log.Logger
import js7.base.problem.Problem
import js7.base.test.OurTestSuite
import js7.base.thread.CatsBlocking.syntax.*
import js7.base.time.ScalaTime.*
import js7.base.utils.ScalaUtils.syntax.*
import js7.data.agent.AgentPath
import js7.data.agent.AgentRefStateEvent.{AgentReady, AgentReset}
import js7.data.controller.ControllerCommand.ResetAgent
import js7.data.item.{ItemOperation, UnsignedSimpleItem, VersionId}
import js7.data.order.OrderEvent.{OrderProcessed, OrderStdoutWritten}
import js7.data.order.{FreshOrder, OrderId, OrderOutcome}
import js7.data.workflow.{Workflow, WorkflowPath}
import js7.journal.file.JournalFiles.listJournalFiles
import js7.tests.agent.ResetAgentFreshControllerTest.*
import js7.tests.jobs.SemaphoreJob
import js7.tests.testenv.DirectoryProviderForScalaTest

/** A fresh Controller (same ControllerId, new journal and ControllerRunId) calls
  * ResetAgent(force). The Agent is still dedicated to the old Controller.
  * The Reset resets the Agent: it kills the running processes and deletes its journal.
  */
final class ResetAgentFreshControllerTest extends OurTestSuite, DirectoryProviderForScalaTest:

  private given IORuntime = ioRuntime

  protected val agentPaths = Seq(agentPath)
  protected val items = Seq(workflow)

  override protected def agentConfig = config"""
    js7.job.execution.signed-script-injection-allowed = on
    """.withFallback(super.agentConfig)

  private lazy val controllerStateDir = directoryProvider.controllerEnv.stateDir / "controller"

  private def itemOperations: Stream[IO, ItemOperation] =
    Stream.iterable[IO, UnsignedSimpleItem](directoryProvider.agentRefs ++ directoryProvider.subagentItems)
      .map(ItemOperation.AddOrChangeSimple(_)) ++
    Stream.emit(ItemOperation.AddVersion(versionId)) ++
    Stream.emit(ItemOperation.AddOrChangeSigned.apply(
      directoryProvider.itemSigner.toSignedString(workflow.withVersion(versionId))))

  "ResetAgent(force) of a fresh Controller resets the running Agent and kills its processes" in:
    val orderId = OrderId("BLOCKED")

    directoryProvider.runAgents() { agents =>
      directoryProvider.runController() { controller =>
        controller.eventWatch.await[AgentReady]()
        controller.addOrderBlocking(FreshOrder(orderId, workflow.path))
        controller.eventWatch.await[OrderStdoutWritten](_.key == orderId)
      }

      // Delete the journal files. ControllerId stays unchanged.
      for j <- listJournalFiles(controllerStateDir) do
        logger.info(s"💥 DELETE ${j.file.getFileName} 💥")
        delete(j.file)

      try
        directoryProvider.runController() { controller =>
          controller.updateItemsAsSystemUser(itemOperations).await(99.s).orThrow

          val eventId = controller.eventWatch.lastAddedEventId

          // ResetAgent without force is rejected by the Controller.
          val checked = controller.api.executeCommand(ResetAgent(agentPath)).await(99.s)
          assert(checked == Left(Problem("AgentRef is already in Reset(Fresh) state")))

          controller.execCmd(ResetAgent(agentPath, force = true))
          controller.eventWatch.await[AgentReset](after = eventId)
          logger.info("✔︎ AgentReset persisted by the fresh Controller")
        }
      finally
        // The Reset kills the process, but release the semaphore anyway
        TestJob.continue()

      // The Agent has been reset: the process was killed, so the order is disrupted
      val processed = agents.head.eventWatch.await[OrderProcessed](_.key == orderId)
      processed.head.value.event match
        case OrderProcessed(outcome: OrderOutcome.Disrupted) => ()
        case o => fail(s"Unexpected $o")

      // The Agent has shut down after the reset
      agents.head.untilTerminated.await(99.s)
    }


object ResetAgentFreshControllerTest:
  private val logger = Logger[this.type]
  private val agentPath = AgentPath("AGENT")
  private val workflow = Workflow(
    WorkflowPath("WORKFLOW"),
    Seq(TestJob.execute(agentPath)))

  private val versionId = VersionId("INITIAL")

  final class TestJob extends SemaphoreJob(TestJob)
  object TestJob extends SemaphoreJob.Companion[TestJob]
