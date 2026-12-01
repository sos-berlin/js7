package js7.service.lz4

import java.io.{InputStream, OutputStream}
import js7.base.io.{SeekableInputStream, SeekableOutputStream}
import js7.base.log.Logger
import js7.base.log.reader.LogIndexConf
import js7.base.log.reader.recompressors.Recompressor
import js7.base.utils.Atomic
import js7.base.utils.Tests.isTest
import js7.service.lz4.Lz4InputStream
import js7.service.lz4.Lz4Recompressor.*
import net.jpountz.lz4.{LZ4Compressor, LZ4Factory, LZ4FastDecompressor}

final class Lz4Recompressor(
  makeCompressor: () => LZ4Compressor,
  makeDecompressor: () => LZ4FastDecompressor,
  name: String)
extends
  Recompressor:

  def this() = this(
    () => LZ4Factory.fastestJavaInstance.fastCompressor(),
    () => LZ4Factory.fastestJavaInstance.fastDecompressor(),
    "lz4")

  if !used.getAndSet(true) then
    logger.info("Using LZ4 compression")

  override def isFast = true

  def findRecompressor(name: String) =
    name match
      case "lz4" => Some(if isTest then this else FastestLz4)
      case "lz4/java" => Some(this)
      case "lz4/fastest" => Some(FastestLz4)
      case _ => None

  protected def newCompressiongOutputStream(out: OutputStream)(using conf: LogIndexConf)
  : SeekableOutputStream =
    Lz4OutputStream(out, makeCompressor, bufferSize = conf.fileBufferSize)

  def decompressingInputStream(in: InputStream)(using conf: LogIndexConf)
  : SeekableInputStream =
    Lz4InputStream(in, makeDecompressor, bufferSize = conf.fileBufferSize)

  override def toString = "Lz4Recompressor"


private object Lz4Recompressor:

  private val logger = Logger[this.type]
  private val used = Atomic(false)

  // Don't use FastestLz4 in tests
  private val FastestLz4 = Lz4Recompressor(
    () => LZ4Factory.fastestInstance.fastCompressor(),
    () => LZ4Factory.fastestInstance.fastDecompressor(),
    "lz4/native")
