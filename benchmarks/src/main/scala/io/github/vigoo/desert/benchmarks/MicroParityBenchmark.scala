package io.github.vigoo.desert.benchmarks

import io.github.vigoo.desert.Evolution.FieldAdded
import io.github.vigoo.desert.{BinaryCodec, DeduplicatedString, deserializeFromArray, evolutionSteps, serializeToArray}
import io.github.vigoo.desert.internal.{ByteArrayBinaryInput, ByteArrayBinaryOutput}
import io.github.vigoo.desert.shapeless.DerivedBinaryCodec
import io.github.vigoo.desert.ziosupport.{byteChunkCodec, chunkCodec}
import org.openjdk.jmh.annotations._
import zio.Chunk

import java.util.concurrent.TimeUnit

@evolutionSteps(FieldAdded("tags", Vector.empty[String]))
final case class ParityBenchRecord(
    id: Int,
    name: String,
    score: Double,
    active: Boolean,
    tags: Vector[String]
)
object ParityBenchRecord {
  implicit val codec: BinaryCodec[ParityBenchRecord] = DerivedBinaryCodec.derive
}

@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.MICROSECONDS)
@State(Scope.Benchmark)
@Fork(value = 1)
@Warmup(iterations = 3, time = 1, timeUnit = TimeUnit.SECONDS)
@Measurement(iterations = 5, time = 1, timeUnit = TimeUnit.SECONDS)
class MicroParityBenchmark {
  private def getOrFail[L, R](e: Either[L, R]): R = e match {
    case Left(err) => throw new RuntimeException(s"Failed: $err")
    case Right(v)  => v
  }

  val i32Val: Int                         = 123456789
  var i32Bytes: Array[Byte]               = _
  val str43: String                       = "The quick brown fox jumps over the lazy dog"
  var str43Bytes: Array[Byte]             = _
  val optI32: Option[Int]                 = Some(42)
  val vecI32_1000: Array[Int]             = Array.tabulate(1000)(identity)
  val vecI32_10000: Array[Int]            = Array.tabulate(10000)(identity)
  val vecStr100: Vector[String]           = Vector.tabulate(100)(i => s"item$i")
  val mapStrI32_100: Map[String, Int]     = (0 until 100).map(i => s"key$i" -> i).toMap
  val bytes4096: Chunk[Byte]              = Chunk.fromArray(Array.fill[Byte](4096)('x'.toByte))
  val bytes65536: Chunk[Byte]             = Chunk.fromArray(Array.fill[Byte](65536)('x'.toByte))
  val raw4096: Array[Byte]                = Array.fill[Byte](4096)('x'.toByte)
  val evolvedRecord: ParityBenchRecord    =
    ParityBenchRecord(12345, "benchmark-record-name", 0.1234, active = true, Vector("alpha", "beta", "gamma", "delta"))
  val dedupStrings100: Vector[DeduplicatedString] =
    Vector.fill(100)(DeduplicatedString("repeated-deduplicated-string"))

  @Setup
  def setup(): Unit = {
    i32Bytes = getOrFail(serializeToArray(i32Val))
    str43Bytes = getOrFail(serializeToArray(str43))
  }

  @Benchmark def serializeI32(): Array[Byte] = getOrFail(serializeToArray(i32Val))
  @Benchmark def deserializeI32(): Int       = getOrFail(deserializeFromArray[Int](i32Bytes))

  @Benchmark def serializeString43(): Array[Byte] = getOrFail(serializeToArray(str43))
  @Benchmark def deserializeString43(): String    = getOrFail(deserializeFromArray[String](str43Bytes))

  @Benchmark def roundtripOptionI32(): Option[Int] = {
    val bs = getOrFail(serializeToArray(optI32))
    getOrFail(deserializeFromArray[Option[Int]](bs))
  }

  @Benchmark def roundtripVecI32_1000(): Array[Int] = {
    val bs = getOrFail(serializeToArray(vecI32_1000))
    getOrFail(deserializeFromArray[Array[Int]](bs))
  }

  @Benchmark def roundtripVecI32_10000(): Array[Int] = {
    val bs = getOrFail(serializeToArray(vecI32_10000))
    getOrFail(deserializeFromArray[Array[Int]](bs))
  }

  @Benchmark def roundtripVecString100(): Vector[String] = {
    val bs = getOrFail(serializeToArray(vecStr100))
    getOrFail(deserializeFromArray[Vector[String]](bs))
  }

  @Benchmark def roundtripMapStringI32_100(): Map[String, Int] = {
    val bs = getOrFail(serializeToArray(mapStrI32_100))
    getOrFail(deserializeFromArray[Map[String, Int]](bs))
  }

  @Benchmark def roundtripBytes4096(): Chunk[Byte] = {
    val bs = getOrFail(serializeToArray(bytes4096))
    getOrFail(deserializeFromArray[Chunk[Byte]](bs))
  }

  @Benchmark def roundtripBytes65536(): Chunk[Byte] = {
    val bs = getOrFail(serializeToArray(bytes65536))
    getOrFail(deserializeFromArray[Chunk[Byte]](bs))
  }

  @Benchmark def roundtripCompressed4096(): Array[Byte] = {
    val out = new ByteArrayBinaryOutput(256)
    out.writeCompressedByteArray(raw4096)
    val in = new ByteArrayBinaryInput(out.toByteArray)
    in.readCompressedByteArray()
  }

  @Benchmark def roundtripEvolvedRecord(): ParityBenchRecord = {
    val bs = getOrFail(serializeToArray(evolvedRecord))
    getOrFail(deserializeFromArray[ParityBenchRecord](bs))
  }

  @Benchmark def roundtripDedupStrings100(): Vector[DeduplicatedString] = {
    val bs = getOrFail(serializeToArray(dedupStrings100))
    getOrFail(deserializeFromArray[Vector[DeduplicatedString]](bs))
  }
}
