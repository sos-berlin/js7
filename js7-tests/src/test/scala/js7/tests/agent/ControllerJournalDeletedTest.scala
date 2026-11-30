package js7.tests.agent

import cats.effect.IO
import cats.effect.unsafe.IORuntime
import fs2.Stream
import java.nio.file.Files.delete
import js7.base.configutils.Configs.HoconStringInterpolator
import js7.base.fs2utils.StreamExtensions.:+
import js7.base.io.file.FileUtils.syntax.*
import js7.base.log.Logger
import js7.base.test.OurTestSuite
import js7.base.thread.CatsBlocking.syntax.*
import js7.base.time.ScalaTime.*
import js7.base.utils.ScalaUtils.syntax.*
import js7.data.agent.AgentPath
import js7.data.agent.AgentRefStateEvent.{AgentCouplingFailed, AgentReady}
import js7.data.agent.Problems.AgentAlreadyDedicatedProblem
import js7.data.item.{ItemOperation, UnsignedSimpleItem, VersionId}
import js7.data.item.ItemOperation.{AddOrChangeSigned, AddOrChangeSimple, AddVersion}
import js7.data.order.OrderEvent.OrderStdoutWritten
import js7.data.order.{FreshOrder, OrderId}
import js7.data.workflow.{Workflow, WorkflowPath}
import js7.journal.file.JournalFiles.listJournalFiles
import js7.tests.agent.ControllerJournalDeletedTest.*
import js7.tests.jobs.SemaphoreJob
import js7.tests.testenv.DirectoryProviderForScalaTest

/** A Controller with a deleted journal (same ControllerId) attaches to an existing Agent. */
final class ControllerJournalDeletedTest extends OurTestSuite, DirectoryProviderForScalaTest:

  private given IORuntime = ioRuntime

  protected val agentPaths = Seq(agentPath)
  protected val items = Seq(workflow)

  override protected def agentConfig = config"""
    js7.job.execution.signed-script-injection-allowed = on
    """.withFallback(super.agentConfig)

  private lazy val controllerStateDir = directoryProvider.controllerEnv.stateDir / "controller"

  private def itemOperations: Stream[IO, ItemOperation] =
    Stream.iterable[IO, UnsignedSimpleItem](
      directoryProvider.agentRefs ++ directoryProvider.subagentItems
    ).map(AddOrChangeSimple(_)) :+
      AddVersion(versionId) :+
      AddOrChangeSigned:
        directoryProvider.itemSigner.toSignedString(workflow.withVersion(versionId))

  "Agent keeps running while Controller journal is deleted: new Controller is refused" in:
    val orderId = OrderId("BLOCKED")

    directoryProvider.runAgents() { _ =>
      directoryProvider.runController() { controller =>
        controller.awaitNext[AgentReady]()
        controller.addOrderBlocking(FreshOrder(orderId, workflow.path))
        controller.awaitNextKey[OrderStdoutWritten](orderId)
      }

      // Controller is terminated. Delete its journal files. ControllerId stays unchanged.
      for j <- listJournalFiles(controllerStateDir) do
        logger.info(s"DELETE ${j.file.getFileName}")
        delete(j.file)

      try
        // Agent continues, its order is still blocked by the semaphore
        directoryProvider.runController() { controller =>
          // The journal is new, so the items must be added again
          controller.updateItemsAsSystemUser(itemOperations).await(99.s).orThrow

          // The new ControllerRunId is refused by the Agent, which is already dedicated
          val failed = controller.eventWatch.awaitNextKey[AgentCouplingFailed](agentPath,
            ke => ke.event.problem.is(AgentAlreadyDedicatedProblem))
          logger.info(s"👀 refused: ${failed.head.value.problem}")
        }
      finally
        // Let the blocked order finish, so that the Agent can shut down
        TestJob.continue()
    }


object ControllerJournalDeletedTest:
  private val logger = Logger[this.type]
  private val agentPath = AgentPath("AGENT")
  private val workflow = Workflow(
    WorkflowPath("WORKFLOW"),
    Seq(TestJob.execute(agentPath)))

  private val versionId = VersionId("INITIAL")

  final class TestJob extends SemaphoreJob(TestJob)
  object TestJob extends SemaphoreJob.Companion[TestJob]
