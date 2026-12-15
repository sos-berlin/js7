package js7.tests.controller.proxy

import cats.effect.unsafe.IORuntime
import java.nio.file.Files
import js7.base.io.file.FileUtils.syntax.RichPath
import js7.base.log.Logger
import js7.base.test.OurTestSuite
import js7.base.thread.CatsBlocking.syntax.*
import js7.base.time.ScalaTime.*
import js7.data.event.{EventId, KeyedEvent}
import js7.data.order.OrderEvent.OrderFinished
import js7.data.order.{FreshOrder, OrderId}
import js7.data.workflow.{Workflow, WorkflowPath}
import js7.journal.file.JournalFiles
import js7.proxy.JournaledProxy.EventNotApplicableException
import js7.tests.controller.proxy.CorruptJournalProxyLoopTest.*
import js7.tests.testenv.DirectoryProviderForScalaTest
import scala.jdk.CollectionConverters.*

/** Looks for a reconnect loop inside the Proxy, caused by an inapplicable event.
  *
  * The Controller runs an Order through an empty Workflow and is terminated.
  * In the first journal file, the OrderId of the OrderFinished event is changed
  * to an unknown OrderId. The Controller itself does not read this file when restarting,
  * because it recovers from the snapshot in the newest journal file.
  * The Proxy client starts with fromEventId=Some(0) and reads the old events,
  * including the OrderFinished event of an unknown Order, which the Proxy cannot apply.
  *
  * The Proxy must fail with an EventNotApplicableException and must not recouple in a loop.
  */
final class CorruptJournalProxyLoopTest extends OurTestSuite, DirectoryProviderForScalaTest:

  private given IORuntime = ioRuntime

  protected val agentPaths = Nil
  protected val items = Seq(workflow)

  "Proxy reads an OrderFinished event for an unknown OrderId" in:
    // Run an Order, then terminate the Controller
    directoryProvider.runController(): controller =>
      controller.runOrder(FreshOrder(orderId, workflow.path))

    // Change the OrderId of the OrderFinished event in the first journal file
    val journalFileBase = directoryProvider.controllerEnv.stateDir / "controller"
    val firstFile = JournalFiles.listJournalFiles(journalFileBase).head.file
    val lines = Files.readAllLines(firstFile).asScala.toVector
    val finishedLine = lines.filter(_.contains(""""TYPE":"OrderFinished"""")) match
      case Vector(line) => line
      case o => fail(s"Expected exactly one OrderFinished line, but got: $o")
    val corruptedLine = finishedLine.replace(
      s""""Key":"${orderId.string}"""",
      s""""Key":"${unknownOrderId.string}"""")
    assert(corruptedLine != finishedLine)
    logger.info(s"Changed journal line in ${firstFile.getFileName}: $corruptedLine")
    Files.write(firstFile,
      lines.map(line => if line == finishedLine then corruptedLine else line).asJava)

    directoryProvider.runController(): controller =>
      val result = controller.api
        .eventAndStateStream(fromEventId = Some(EventId.BeforeFirst))
        .map(_.stampedEvent.value)
        .collect:
          case KeyedEvent(id: OrderId, _: OrderFinished) => id
        .head
        .timeout(10.s)
        .compile.last
        .attempt
        .await(99.s)
      logger.info(s"Client received $result")
      result match
        case Left(_: EventNotApplicableException) => succeed
        case o => fail(s"Expected EventNotApplicableException, but got: $o")


object CorruptJournalProxyLoopTest:
  private val logger = Logger[this.type]

  private val workflow = Workflow(WorkflowPath("WORKFLOW") ~ "INITIAL", Nil)
  private val orderId = OrderId("ORDER")
  private val unknownOrderId = OrderId("UNKNOWN-ORDER")
