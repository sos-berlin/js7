package js7.tests.subagent

import java.io.IOException
import java.net.{ServerSocket, Socket, SocketException, SocketTimeoutException}
import java.nio.charset.StandardCharsets.ISO_8859_1
import java.util.concurrent.TimeUnit.SECONDS
import java.util.concurrent.{ConcurrentLinkedQueue, CountDownLatch}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger}
import js7.base.configutils.Configs.HoconStringInterpolator
import js7.base.log.Logger
import js7.base.problem.Checked.*
import js7.base.test.OurTestSuite
import js7.base.time.ScalaTime.*
import js7.base.web.Uri
import js7.common.utils.FreeTcpPortFinder.findFreeTcpPort
import js7.data.order.OrderEvent.{OrderFinished, OrderProcessed, OrderStdoutWritten}
import js7.data.order.{FreshOrder, OrderEvent, OrderId, OrderOutcome}
import js7.data.workflow.{Workflow, WorkflowPath}
import js7.tests.jobs.SemaphoreJob
import js7.tests.subagent.SubagentConnectionResetTest.*
import js7.tests.subagent.SubagentTester.agentPath
import scala.compiletime.uninitialized
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

/** Director's StartOrderProcess command is hit by a TCP "Connection reset",
  * either before the Subagent has received the command, or after the Subagent has received
  * and executed the command, but before the Director has received the response.
  * The command must be repeated and the order must not fail with
  * `OrderProcessed(Disrupted(Other(StreamTcpException: ... Connection reset)))`. */
final class SubagentConnectionResetTest extends OurTestSuite, SubagentTester:

  protected val agentPaths = Seq(agentPath)
  override protected val primarySubagentsDisabled = true

  private lazy val proxyPort = findFreeTcpPort()

  /** The Controller (and Director) reach the Subagent via the proxy. */
  private lazy val proxiedSubagentItem =
    bareSubagentItem.copy(uri = Uri(s"http://localhost:$proxyPort"))

  protected lazy val items = Seq(workflow, proxiedSubagentItem)

  // The ResettingProxy recognizes the command in the uncompressed request body
  override protected def agentConfig = config"""
    js7.web.client.compression = off
    """.withFallback(super.agentConfig)

  private var proxy: ResettingProxy = uninitialized

  override def beforeAll() =
    proxy = ResettingProxy(
      listenPort = proxyPort,
      targetPort = bareSubagentItem.uri.port.orThrow)
    super.beforeAll()

  override def afterAll() =
    try super.afterAll()
    finally for o <- Option(proxy) do o.close()

  "Connection reset while the Director sends StartOrderProcess is retried" in:
    controller.resetLastWatchedEventId()
    TestSemaphoreJob.reset()
    // Let the job never block, so a failed test does not leave a blocked process behind,
    // which would hang the Agent's termination (also if the job would be started twice).
    TestSemaphoreJob.continue(2)
    val orderId = OrderId("CONNECTION-RESET")

    // The Subagent itself listens on its own port, not on the proxy's
    runSubagent(bareSubagentItem): _ =>
      proxy.resetNextStartOrderProcess(1)
      controller.addOrderBlocking(FreshOrder(orderId, workflow.path))

      // OrderProcessingStarted is emitted before the command is sent to the Subagent.
      // The job's stdout line shows that the retried command has arrived.
      controller.awaitNextKey[OrderStdoutWritten](orderId)
      controller.awaitNextKey[OrderFinished](orderId)

    assert(proxy.resetCount == 1)

    val outcomes = eventWatch.eventsByKey[OrderEvent](orderId).collect:
      case o: OrderProcessed => o.outcome
    assert(outcomes == Seq(OrderOutcome.succeeded))

  "Repeated Connection reset is retried with increasing delays (Delayer)" in:
    controller.resetLastWatchedEventId()
    TestSemaphoreJob.reset()
    // Let the job never block, so a failed test does not leave a blocked process behind,
    // which would hang the Agent's termination (also if the job would be started twice).
    TestSemaphoreJob.continue(2)
    val orderId = OrderId("REPEATED-CONNECTION-RESET")
    val resetCountBefore = proxy.resetCount

    runSubagent(bareSubagentItem): _ =>
      proxy.resetNextStartOrderProcess(2)
      controller.addOrderBlocking(FreshOrder(orderId, workflow.path))

      // OrderProcessingStarted is emitted before the command is sent to the Subagent.
      // The job's stdout line shows that the (retried) command has arrived.
      controller.awaitNextKey[OrderStdoutWritten](orderId)
      val arrivedAt = System.nanoTime
      controller.awaitNextKey[OrderFinished](orderId)

      assert(proxy.resetCount - resetCountBefore == 2)
      val Seq(firstResetAt, secondResetAt) = proxy.resetNanos.drop(resetCountBefore): @unchecked
      val firstDelayMs = (secondResetAt - firstResetAt) / 1_000_000
      val secondDelayMs = (arrivedAt - secondResetAt) / 1_000_000
      // DelayConf.default: 1s before the first retry, 3s before the second.
      // The Delayer subtracts the duration of the failed attempt from the delay, so we allow
      // for shorter delays. A constant retry delay would not satisfy both conditions.
      assert(firstDelayMs >= 500 && firstDelayMs < 2000,
        s"Unexpected first retry delay: ${firstDelayMs}ms")
      assert(secondDelayMs >= 2500 && secondDelayMs < 5000,
        s"Unexpected second retry delay: ${secondDelayMs}ms")

    val outcomes = eventWatch.eventsByKey[OrderEvent](orderId).collect:
      case o: OrderProcessed => o.outcome
    assert(outcomes == Seq(OrderOutcome.succeeded))

  "Connection reset after the Subagent has executed StartOrderProcess (response lost)" in:
    controller.resetLastWatchedEventId()
    TestSemaphoreJob.reset()
    // Let the job never block, so a failed test does not leave a blocked process behind,
    // which would hang the Agent's termination (also if the job would be started twice).
    TestSemaphoreJob.continue(2)
    val orderId = OrderId("RESPONSE-LOST")
    val resetCountBefore = proxy.resetCount

    runSubagent(bareSubagentItem): _ =>
      proxy.resetNextStartOrderProcess(1, loseResponse = true)
      controller.addOrderBlocking(FreshOrder(orderId, workflow.path))

      controller.awaitNextKey[OrderStdoutWritten](orderId)
      controller.awaitNextKey[OrderFinished](orderId)

      assert(proxy.resetCount - resetCountBefore == 1)

    val events = eventWatch.eventsByKey[OrderEvent](orderId)
    // The repeated command must not start the job a second time
    assert(events.count(_.isInstanceOf[OrderStdoutWritten]) == 1)
    val outcomes = events.collect:
      case o: OrderProcessed => o.outcome
    assert(outcomes == Seq(OrderOutcome.succeeded))

  "Response lost, and the released OrderProcessed overtakes the repeated StartOrderProcess" in:
    // The repeated StartOrderProcess is still on its way, when the process terminates.
    // The Director releases the OrderProcessed event (ReleaseEvents has its own channel),
    // before the repeated StartOrderProcess arrives at the Subagent.
    // The Subagent must still detect the duplicate StartOrderProcess,
    // because it detaches the Order not with ReleaseEvents but with DetachProcessedOrders,
    // which follows the repeated StartOrderProcess in the command queue.
    controller.resetLastWatchedEventId()
    TestSemaphoreJob.reset()
    val orderId = OrderId("OVERTAKING-RELEASE")
    val resetCountBefore = proxy.resetCount

    runSubagent(bareSubagentItem): _ =>
      proxy.resetNextStartOrderProcess(1, loseResponse = true)
      val hold = proxy.holdNextStartOrderProcess()
      controller.addOrderBlocking(FreshOrder(orderId, workflow.path))

      // The job is still running when the Director repeats the StartOrderProcess
      hold.awaitHeld()
      assert(proxy.resetCount - resetCountBefore == 1)

      // Two permits, so that a duplicate process would not block
      TestSemaphoreJob.continue(2)
      controller.awaitNextKey[OrderProcessed](orderId)
      sleep(1.s) // Let ReleaseEvents arrive at the Subagent

      hold.release()
      controller.awaitNextKey[OrderFinished](orderId)

    val events = eventWatch.eventsByKey[OrderEvent](orderId)
    // The repeated command must not start the job a second time
    assert(events.count(_.isInstanceOf[OrderStdoutWritten]) == 1)
    val outcomes = events.collect:
      case o: OrderProcessed => o.outcome
    assert(outcomes == Seq(OrderOutcome.succeeded))


object SubagentConnectionResetTest:
  private val logger = Logger[this.type]

  private val workflow = Workflow(
    WorkflowPath("WORKFLOW") ~ "INITIAL",
    Seq(
      TestSemaphoreJob.execute(agentPath)))

  final class TestSemaphoreJob extends SemaphoreJob(TestSemaphoreJob)
  object TestSemaphoreJob extends SemaphoreJob.Companion[TestSemaphoreJob]

  /** A TCP proxy, which forwards bytes unchanged,
    * but aborts the connection (TCP RST) when it sees a StartOrderProcess command,
    * either before forwarding the request or, with `loseResponse`, before forwarding the response.
    * After the resets, it may hold back the next StartOrderProcess command.
    *
    * The proxy recognizes the command in the first bytes of a request,
    * so it does not parse HTTP completely. */
  private final class ResettingProxy(listenPort: Int, targetPort: Int) extends AutoCloseable:
    private val server = ServerSocket(listenPort)
    private val toReset = AtomicInteger(0)
    @volatile private var nextHold: Option[Hold] = None
    @volatile private var loseResponse = false
    private val _resetNanos = ConcurrentLinkedQueue[Long]()
    @volatile private var closed = false

    startThread("ResettingProxy"):
      try
        while !closed do
          val client = server.accept()
          startThread("ResettingProxy-connection"):
            handleConnection(client)
      catch case NonFatal(t) =>
        if !closed then logger.error(s"ResettingProxy accept: $t", t)

    def resetNextStartOrderProcess(n: Int, loseResponse: Boolean = false): Unit =
      this.loseResponse = loseResponse
      toReset.set(n)

    /** Hold back the next StartOrderProcess command (after the resets) until released. */
    def holdNextStartOrderProcess(): Hold =
      val hold = Hold()
      nextHold = Some(hold)
      hold

    def resetCount: Int =
      _resetNanos.size

    /** System.nanoTime of each reset, in order. */
    def resetNanos: Seq[Long] =
      _resetNanos.asScala.toSeq

    def close(): Unit =
      closed = true
      server.close()

    private def handleConnection(client: Socket): Unit =
      val upstream =
        try Socket("localhost", targetPort)
        catch case _: IOException =>
          abort(client)
          return
      val resetOnResponse = AtomicBoolean(false)
      startThread("ResettingProxy-downstream"):
        try serverToClient(upstream, client, resetOnResponse)
        finally closeQuietly(client)
      try
        clientToServer(client, upstream, resetOnResponse)
      catch case NonFatal(t) =>
        if !closed && !t.isInstanceOf[SocketException] then
          logger.warn(s"ResettingProxy: $t")
      finally
        closeQuietly(upstream)
        closeQuietly(client)

    private def clientToServer(client: Socket, upstream: Socket, resetOnResponse: AtomicBoolean)
    : Unit =
      val in = client.getInputStream
      val out = upstream.getOutputStream
      val buffer = new Array[Byte](64 * 1024)
      var n = in.read(buffer)
      while n != -1 do
        var data = buffer.take(n)
        if isCommandPost(data) && (toReset.get > 0 || nextHold.isDefined) then
          data = readMore(client, data)
          if asString(data).contains("StartOrderProcess") then
            if toReset.getAndUpdate(n => (n - 1) max 0) > 0 then
              if loseResponse then
                // Forward the request, but reset the connection when the response arrives
                resetOnResponse.set(true)
              else
                _resetNanos.add(System.nanoTime)
                logger.info("ResettingProxy: ⚡ Resetting connection due to StartOrderProcess")
                abort(client)
                abort(upstream)
                return
            else
              for hold <- nextHold do
                nextHold = None
                logger.info("ResettingProxy: ⏸ Holding back StartOrderProcess")
                hold.hold()
                logger.info("ResettingProxy: ▶ Forwarding StartOrderProcess")
        out.write(data)
        out.flush()
        n = in.read(buffer)

    /** Read the rest of the request, until the command is recognizable. */
    private def readMore(client: Socket, firstChunk: Array[Byte]): Array[Byte] =
      val in = client.getInputStream
      var data = firstChunk
      val buffer = new Array[Byte](64 * 1024)
      client.setSoTimeout(200)
      try
        while !asString(data).contains("StartOrderProcess") && data.length < 256 * 1024 do
          val n = in.read(buffer)
          if n == -1 then return data
          data = data ++ buffer.take(n)
      catch case _: SocketTimeoutException => ()
      finally client.setSoTimeout(0)
      data

    private def isCommandPost(data: Array[Byte]): Boolean =
      val firstLine = asString(data).takeWhile(_ != '\r')
      firstLine.startsWith("POST ") && firstLine.contains("/subagent/api/command")

    private def asString(data: Array[Byte]) =
      new String(data, ISO_8859_1)

    private def serverToClient(upstream: Socket, client: Socket, resetOnResponse: AtomicBoolean)
    : Unit =
      try
        val in = upstream.getInputStream
        val out = client.getOutputStream
        val buffer = new Array[Byte](64 * 1024)
        var n = in.read(buffer)
        while n != -1 do
          if resetOnResponse.get then
            _resetNanos.add(System.nanoTime)
            logger.info:
              "ResettingProxy: ⚡ Resetting connection due to response to StartOrderProcess"
            abort(client)
            abort(upstream)
            return
          out.write(buffer, 0, n)
          out.flush()
          n = in.read(buffer)
      catch case _: IOException => ()

    /** Close with TCP RST instead of FIN. */
    private def abort(socket: Socket): Unit =
      try
        socket.setSoLinger(true, 0)
        socket.close()
      catch case NonFatal(_) => ()

    private def closeQuietly(socket: Socket): Unit =
      try socket.close()
      catch case NonFatal(_) => ()

    private def startThread(name: String)(body: => Unit): Unit =
      val thread = new Thread(name):
        override def run() = body
      thread.setDaemon(true)
      thread.start()


  private final class Hold:
    private val held = CountDownLatch(1)
    private val released = CountDownLatch(1)

    def awaitHeld(): Unit =
      assert(held.await(99, SECONDS), "StartOrderProcess has not been held back")

    def release(): Unit =
      released.countDown()

    private[SubagentConnectionResetTest] def hold(): Unit =
      held.countDown()
      released.await(99, SECONDS)
