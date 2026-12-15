package js7.tests.controller.proxy

import cats.effect.unsafe.IORuntime
import io.circe.Json
import io.circe.parser.parse as parseJson
import java.nio.file.Files
import java.util.concurrent.TimeoutException
import js7.base.io.file.FileUtils.syntax.RichPath
import js7.base.log.Logger
import js7.base.test.OurTestSuite
import js7.base.thread.CatsBlocking.syntax.*
import js7.base.time.ScalaTime.*
import js7.base.utils.Tests.isIntelliJIdea
import js7.data.event.EventId
import js7.data.order.{FreshOrder, OrderId}
import js7.data.workflow.{Workflow, WorkflowPath}
import js7.journal.file.JournalFiles
import js7.tests.controller.proxy.UnknownEventTypeProxyLoopTest.*
import js7.tests.testenv.DirectoryProviderForScalaTest
import scala.jdk.CollectionConverters.*

/* Maybe solved in 2.9.2:
Tu 14:18:31.599 WARN  UnknownEventTypeProxyLoopTest-Controller-#2-4 GenericEventRoute - JSON DecodingFailure at : Unexpected JSON {"TYPE": "UNKNOWN", ...} for js7.data.controller.ControllerState.keyedEventJsonCodec: KeyedEventTypedJsonCodec[Event]
Tu 14:18:32.613 ERROR UnknownEventTypeProxyLoopTest-Controller-#2-3 ActorSystemImpl - Error during processing of request: '2 is out of bounds (min 0, max 1)'. Completing with 500 Internal Server Error response. To change default exception handling behavior, provide a custom ExceptionHandler.
java.lang.IndexOutOfBoundsException: 2 is out of bounds (min 0, max 1) !!!
at scala.collection.generic.CommonErrors$.indexOutOfBounds(CommonErrors.scala:23) ~[scala-library-2.13.16.jar:?]
at scala.collection.mutable.ArrayBuffer.apply(ArrayBuffer.scala:103) ~[scala-library-2.13.16.jar:?]
at js7.journal.recover.TransactionReader.a$proxy2$1(TransactionReader.scala:43) ~[idea-classes/:?]
at js7.journal.recover.TransactionReader.positionAndEventId$$anonfun$1(TransactionReader.scala:43) ~[idea-classes/:?]
at js7.base.utils.ScalaUtils$syntax$RichBoolean$.thenSome$extension(ScalaUtils.scala:772) ~[idea-classes/:?]
at js7.journal.recover.TransactionReader.positionAndEventId(TransactionReader.scala:42) ~[idea-classes/:?]
at js7.journal.recover.JournalReader.positionAndEventId(JournalReader.scala:210) ~[idea-classes/:?]
at js7.journal.recover.JournalReader.position(JournalReader.scala:206) ~[idea-classes/:?]
...
Suppressed: java.lang.IndexOutOfBoundsException: 2 is out of bounds (min 0, max 1)
at scala.collection.generic.CommonErrors$.indexOutOfBounds(CommonErrors.scala:23) ~[scala-library-2.13.16.jar:?]
at scala.collection.mutable.ArrayBuffer.apply(ArrayBuffer.scala:103) ~[scala-library-2.13.16.jar:?]
at js7.journal.recover.TransactionReader.a$proxy2$1(TransactionReader.scala:43) ~[idea-classes/:?]
at js7.journal.recover.TransactionReader.positionAndEventId$$anonfun$1(TransactionReader.scala:43) ~[idea-classes/:?]
...
Suppressed: [CIRCULAR REFERENCE: java.lang.IndexOutOfBoundsException: 2 is out of bounds (min 0, max 1)]
*/
/** Looks for a reconnect loop inside the Proxy, caused by an undecodable event.
  *
  * The Controller runs an Order through an empty Workflow and is terminated.
  * In the first journal file, the TYPE of the OrderFinished event is changed
  * to an unknown event type. The Controller itself does not read this file when restarting,
  * because it recovers from the snapshot in the newest journal file.
  * The Proxy client starts with fromEventId=Some(0) and reads the old events,
  * including the event of unknown TYPE, which the Proxy cannot decode.
  *
  * Expected: the Proxy's stream either continues after the corrupted event or fails.
  * It must not silently loop, which would let the test time out.
  *
  */
final class UnknownEventTypeProxyLoopTest extends OurTestSuite, DirectoryProviderForScalaTest:

  private given IORuntime = ioRuntime

  protected val agentPaths = Nil
  protected val items = Seq(workflow)

  "Proxy reads an event of unknown TYPE, Controller logs IndexOutOfBoundsException" in:
    // The test should fail. We keep it only for IndexOutOfBoundsException (see above)
    if !isIntelliJIdea then pending

    // Run an Order, then terminate the Controller
    directoryProvider.runController(): controller =>
      controller.runOrder(FreshOrder(orderId, workflow.path))

    // Change the TYPE of the OrderFinished event in the first journal file
    val journalFileBase = directoryProvider.controllerEnv.stateDir / "controller"
    val firstFile = JournalFiles.listJournalFiles(journalFileBase).head.file
    val lines = Files.readAllLines(firstFile).asScala.toVector
    val finishedLines = lines
      .flatMap(line => parseJson(line).toOption.map(line -> _))
      .filter((_, json) => json.hcursor.get[String]("TYPE").contains("OrderFinished"))
    val (finishedLine, finishedJson) = finishedLines match
      case Vector(o) => o
      case o => fail(s"Expected exactly one OrderFinished line, but got: $o")
    val corruptedEventId = finishedJson.hcursor.get[EventId]("eventId").toOption.get
    val corruptedLine = finishedJson
      .mapObject(_.add("TYPE", Json.fromString(unknownEventType)))
      .noSpaces
    assert(corruptedLine != finishedLine)
    logger.info(s"Changed journal line in ${firstFile.getFileName}: $corruptedLine")
    Files.write(firstFile,
      lines.map(line => if line == finishedLine then corruptedLine else line).asJava)

    directoryProvider.runController(): controller =>
      // Terminate with the first event after the corrupted one, or with an error
      val result = controller.api
        .eventAndStateStream(fromEventId = Some(EventId.BeforeFirst))
        .map(_.stampedEvent)
        .filter(_.eventId > corruptedEventId)
        .head
        .timeout(10.s)
        .compile.last
        .attempt
        .await(99.s)
      logger.info(s"Client's event stream terminated: $result")
      result match
        case Left(t: TimeoutException) => fail(s"Proxy seems to loop: $t")
        case _ =>


object UnknownEventTypeProxyLoopTest:
  private val logger = Logger[this.type]

  private val workflow = Workflow(WorkflowPath("WORKFLOW") ~ "INITIAL", Nil)
  private val orderId = OrderId("ORDER")
  private val unknownEventType = "UNKNOWN"
