package js7.common.http

import cats.effect
import cats.effect.Resource.ExitCase
import cats.effect.{Deferred, IO, Resource, ResourceIO}
import cats.implicits.catsSyntaxApplicativeError
import fs2.Stream
import fs2.interop.reactivestreams.StreamOps
import izumi.reflect.Tag
import js7.base.catsutils.CatsEffectExtensions.startAndForget
import js7.base.log.Logger
import js7.base.log.Logger.syntax.*
import js7.base.time.ScalaTime.DurationRichInt
import js7.base.utils.CatsUtils.syntax.logWhenItTakesLonger
import js7.base.utils.ScalaUtils.syntax.RichThrowable
import js7.common.pekkohttp.ExceptionHandling.webLogger
import org.apache.pekko
import org.apache.pekko.NotUsed
import org.apache.pekko.stream.Materializer
import org.apache.pekko.stream.scaladsl.{JavaFlowSupport, Source}

/**
  * @author Joacim Zschimmer
  */
object StreamingSupport:

  private val logger = Logger[this.type]

  extension [A](stream: Stream[IO, A])

    def toPekkoSourceForHttpResponseX(using Tag[A]): IO[Source[A, NotUsed]] =
      Deferred[IO, IO[Unit]].flatMap: deferredRelease =>
        stream
          .onFinalize:
            deferredRelease.get
              .flatMap: release =>
                //logger
                //  .traceIO(s"toPekkoSourceForHttpResponseX deferred release: ${exitCase.toOutcome[IO]}"):
                release.logWhenItTakesLonger("toPekkoSourceForHttpResponseX.release")
              // Delay needed. Otherwise, the Pekko stream may not be complete !!!
              // Does this relate to
              // - pekko.http.(client|server).stream-cancellation-delay ?
              // - org.apache.pekko.stream.CancellationStrategy.AfterDelay ?
              .delayBy(100.ms)
              .startAndForget // Release in asynchronously, otherwise we will stick in a deadlock !!!
          .toPekkoSourceForHttpResponse
          .allocated
          .flatMap: (source, release) =>
            deferredRelease.complete(release)
              .as(source)

    def toPekkoSourceForHttpResponse(using A: Tag[A]): ResourceIO[Source[A, NotUsed]] =
      //logger.traceResource:
        stream
          .handleErrorWith: throwable =>
            logStreamError(throwable)
            Stream.empty
          .toPekkoSourceResource.map(logPekkoStreamErrorToWebLogAndIgnore)

    def toPekkoSourceResource(using A: Tag[A])
    : ResourceIO[Source[A, NotUsed]] =
      stream
        .onFinalizeCase:
          case ExitCase.Canceled => IO(logger.trace:
            s"◼️  toPekkoSourceResource[${A.tag}] stream canceled")
          case _ => IO.unit
        .toUnicastPublisher
        .map(Source.fromPublisher)

    private def logPekkoStreamErrorToWebLogAndIgnore(source: Source[A, NotUsed])(using Tag[A])
    : Source[A, NotUsed] =
      source.recoverWithRetries(1, throwable =>
        logStreamError(throwable)

        // Letting the throwable pass would close the connection,
        // and the HTTP client sees only: The request's encoding is corrupt:
        // The connection closed with error: Connection reset by peer.
        // => So it seems best to end the stream silently.
        Source.empty)

    private def logStreamError(throwable: Throwable)(using tag: Tag[A]): Unit =
      // These are the only messages logged
      val isDebug = throwable.isInstanceOf[pekko.stream.AbruptTerminationException]
      val msg = s"Terminating Source[${tag.tag}] stream due to error: ${throwable.toStringWithCauses}"
      if isDebug then
        webLogger.debug(msg)
      else
        webLogger.warn(msg)
      if throwable.getStackTrace.nonEmpty then
        logger.debug(msg, throwable)


  extension [Out, Mat](source: Source[Out, Mat])
    def asFs2Stream(bufferSize: Int = 1)(using Tag[Out], Materializer): Stream[IO, Out] =
      logger.traceStream:
        Stream.suspend:
          // Use fs2.interop.flow, not fs2.interop.reactivestreams, because the latter's
          // StreamSubscriber waits uncancelably (F.async_) for the next element.
          // When a concurrent consumer (like mapParallelBatch) has prefetched and the stream
          // is canceled (for example, due to headL), the cancellation would hang until the
          // server sends the next element or the connection times out.
          val publisher = source.runWith(JavaFlowSupport.Sink.asPublisher(fanout = false))
          fs2.interop.flow.fromPublisher[IO](publisher, chunkSize = bufferSize)
        .recoverWith:
          case t @ pekko.stream.SubscriptionWithCancelException.NoMoreElementsNeeded =>
            // NoMoreElementsNeeded means that the sink has stopped reading (e.g. take).
            // This is the only Pekko-to-FS2 bridge, so we handle it here for all callers.
            // Happens also (mostly?) on an overloaded (slow) machine or network. Not clear what
            // that means then (maybe stream breaks only due to a stream-cancellation-delay > 100ms?).
            // See also pekko.http.server.stream-cancellation-delay (default 100ms).
            // TODO Risk: On the server side, this also ends a request body (ndjson upload)
            //  silently, so a truncated upload may be processed and answered as complete.
            //  Not problematic yet. Consider failing server-side request bodies here.
            logger.debug(s"Ignore $t")
            Stream.empty
