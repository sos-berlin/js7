package js7.tests.filewatch

import fs2.Stream
import java.io.File
import java.nio.file.Files.{createDirectory, delete}
import java.nio.file.Paths
import js7.base.configutils.Configs.*
import js7.base.io.file.FileUtils.syntax.*
import js7.base.problem.Checked.*
import js7.base.test.OurTestSuite
import js7.base.thread.CatsBlocking.syntax.*
import js7.base.time.ScalaTime.*
import js7.data.agent.AgentPath
import js7.data.item.BasicItemEvent.{ItemAttached, ItemDeleted}
import js7.data.item.ItemOperation.DeleteSimple
import js7.data.order.OrderEvent.{OrderAdded, OrderDeleted, OrderFinished, OrderProcessingStarted}
import js7.data.order.OrderId
import js7.data.orderwatch.OrderWatchEvent.ExternalOrderVanished
import js7.data.orderwatch.{FileWatch, OrderWatchPath}
import js7.data.value.expression.Expression.StringConstant
import js7.data.value.expression.ExpressionParser.expr
import js7.data.value.expression.scopes.EnvScope
import js7.data.workflow.{Workflow, WorkflowPath}
import js7.tests.filewatch.FileWatchDeletionTest.*
import js7.tests.jobs.SemaphoreJob
import js7.tests.testenv.ControllerAgentForScalaTest

final class FileWatchDeletionTest
extends OurTestSuite, ControllerAgentForScalaTest:

  protected val agentPaths = Seq(agentPath)
  protected val items = Nil // No Workflow, because we add Workflow and FileWatch in same operation

  override protected val controllerConfig = config"""
    js7.auth.users.TEST-USER.permissions = [ UpdateItem ]
    js7.journal.remove-obsolete-files = false
    js7.controller.agent-driver.command-batch-delay = 0ms
    js7.controller.agent-driver.event-buffer-delay = 0ms"""

  override protected def agentConfig = config"""
    js7.job.execution.signed-script-injection-allowed = on
    """

  // Calculate directory path from an environment variable
  private val watchPrefix = (directoryProvider.agentEnvs(0).dataDir / "work").toString + File.separator
  private val watchDirectory = Paths.get(watchPrefix + "files")

  private val envName = getClass.getName
  EnvScope.putForTest(envName, "files")
  private lazy val fileWatch = FileWatch(
    OrderWatchPath("TEST-WATCH"),
    workflow.path,
    agentPath,
    expr(s"${StringConstant.quote(watchPrefix)} ++ env('$envName')"))

  override def beforeAll(): Unit =
    super.beforeAll()

    locally:
      createDirectory(watchDirectory)
      updateItems(workflow, fileWatch)
      eventWatch.awaitNext[ItemAttached](_.event.key == fileWatch.path)

  "JS-2159 Delete a FileWatch while an Order is still running" in:
    TestJob.reset()
    val name = "DELETE-FILEWATCH-WHILE-RUNNING"
    val orderId = OrderId(s"file:TEST-WATCH:$name")
    val file = watchDirectory / name
    file := ""
    eventWatch.awaitNext[OrderProcessingStarted](_.key == orderId)

    /// Delete the FileWatch ///
    controller.api.updateItems(Stream(DeleteSimple(fileWatch.path))).await(99.s).orThrow
    eventWatch.awaitNext[ItemDeleted](_.event.key == fileWatch.path)
    TestJob.continue()
    eventWatch.awaitNext[OrderFinished](_.key == orderId)

    /// Without FileWatch, the file is considered deleted ///
    eventWatch.awaitNext[OrderDeleted](_.key == orderId)
    delete(file)

    updateItems(fileWatch)
    eventWatch.awaitNext[ItemAttached](_.event.key == fileWatch.path)

  "JS-2159 Delete a FileWatch while an Order is waiting for ExternalOrderVanished" in:
    TestJob.reset()
    val name = "DELETE-WHEN-FINISHED"
    val orderId = OrderId(s"file:TEST-WATCH:$name")
    val file = watchDirectory / name
    file := ""
    TestJob.continue()
    eventWatch.awaitNext[OrderProcessingStarted](_.key == orderId)
    eventWatch.awaitNext[OrderFinished](_.key == orderId)

    /// Delete the FileWatch ///
    controller.api.updateItems(Stream(DeleteSimple(fileWatch.path))).await(99.s).orThrow
    eventWatch.awaitNext[OrderDeleted](_.key == orderId)
    delete(file)
    eventWatch.awaitNext[ItemDeleted](_.event.key == fileWatch.path)

    updateItems(fileWatch)
    eventWatch.awaitNext[ItemAttached](_.event.key == fileWatch.path)

  "JS-2159 Delete and add again FileWatch while an Order is still running" in:
    TestJob.reset()

    val name = "DELETE-AND-ADD"
    val orderId = OrderId(s"file:TEST-WATCH:$name")
    val file = watchDirectory / name
    file := ""
    eventWatch.awaitNext[OrderProcessingStarted](_.key == orderId)

    /// Delete the FileWatch ///
    controller.api.updateItems(Stream(DeleteSimple(fileWatch.path))).await(99.s).orThrow
    eventWatch.awaitNext[ExternalOrderVanished](_.key == fileWatch.path)
    eventWatch.awaitNext[ItemDeleted](_.event.key == fileWatch.path)

    /// Add the FileWatch ///
    updateItems(fileWatch)
    eventWatch.awaitNext[ItemAttached](_.event.key == fileWatch.path)

    TestJob.continue()
    eventWatch.awaitNext[OrderFinished](_.key == orderId)
    eventWatch.awaitNext[OrderDeleted](_.key == orderId)

    // Deletion and addition of FileWatch looks like the file has vanished and appeared again.
    // So a second order is added.
    eventWatch.awaitNext[OrderAdded](_.key == orderId)
    delete(file)
    TestJob.continue()
    eventWatch.awaitNext[OrderFinished](_.key == orderId)
    eventWatch.awaitNext[OrderDeleted](_.key == orderId)

  "JS-2293 Delete a FileWatch with multiple Orders waiting for ExternalOrderVanished" in:
    val names = Seq("MULTI-1", "MULTI-2", "MULTI-3")
    val orderIds = names.map(name => OrderId(s"file:TEST-WATCH:$name"))
    for name <- names do watchDirectory / name := ""
    for orderId <- orderIds do eventWatch.awaitKey[OrderProcessingStarted](orderId)

    TestJob.continue(3)
    for orderId <- orderIds do eventWatch.awaitKey[OrderFinished](orderId)

    // Delete the FileWatch //
    deleteItems(fileWatch.path)
    eventWatch.awaitNext[ItemDeleted](_.event.key == fileWatch.path)

    // Orders are deleted //
    for orderId <- orderIds do eventWatch.await[OrderDeleted](_.key == orderId)
    assert(orderIds.forall(orderId => !controllerState.idToOrder.contains(orderId)))

    for name <- names do delete(watchDirectory / name)

    // Restore fileWatch for next test
    updateItems(fileWatch)
    eventWatch.awaitNext[ItemAttached](_.event.key == fileWatch.path)


object FileWatchDeletionTest:
  private val agentPath = AgentPath("AGENT-A")

  private val workflow = Workflow(
    WorkflowPath("WORKFLOW"),
    Seq(
      TestJob.execute(agentPath, processLimit = 100)))

  private class TestJob extends SemaphoreJob(TestJob)
  private object TestJob extends SemaphoreJob.Companion[TestJob]
