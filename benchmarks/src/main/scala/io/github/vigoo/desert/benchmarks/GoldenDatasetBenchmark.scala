package io.github.vigoo.desert.benchmarks

import io.github.vigoo.desert.Evolution.{FieldAdded, FieldMadeOptional, FieldMadeTransient}
import io.github.vigoo.desert._
import io.github.vigoo.desert.shapeless.DerivedBinaryCodec
import org.openjdk.jmh.annotations._

import java.nio.file.{Files, Path}
import java.util.UUID
import java.util.concurrent.TimeUnit
import scala.util.Try

@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.MICROSECONDS)
@State(Scope.Benchmark)
@Fork(value = 1)
@Warmup(iterations = 3, time = 1, timeUnit = TimeUnit.SECONDS)
@Measurement(iterations = 5, time = 1, timeUnit = TimeUnit.SECONDS)
class GoldenDatasetBenchmark {
  var goldenBytes: Array[Byte]    = _
  var goldenModel: GoldenModel    = _

  @Setup
  def setup(): Unit = {
    val p1 = Path.of("golden/dataset1.bin")
    val p2 = Path.of("../golden/dataset1.bin")
    val path = if (Files.exists(p1)) p1 else p2
    goldenBytes = Files.readAllBytes(path)
    goldenModel = deserializeFromArray[GoldenModel](goldenBytes) match {
      case Right(v)  => v
      case Left(err) => throw new RuntimeException(s"Failed to decode dataset1.bin: $err")
    }
  }

  @Benchmark
  def serializeGolden(): Array[Byte] =
    serializeToArray(goldenModel) match {
      case Right(bs) => bs
      case Left(err) => throw new RuntimeException(s"Failed: $err")
    }

  @Benchmark
  def deserializeGolden(): GoldenModel =
    deserializeFromArray[GoldenModel](goldenBytes) match {
      case Right(v)  => v
      case Left(err) => throw new RuntimeException(s"Failed: $err")
    }
}

@evolutionSteps(
  FieldMadeOptional("option"),
  FieldAdded("string", "default string"),
  FieldAdded("set", Set.empty[String])
)
final case class GoldenModel(
    byte: Byte,
    short: Short,
    int: Int,
    long: Long,
    float: Float,
    double: Double,
    boolean: Boolean,
    unit: Unit,
    string: String,
    uuid: UUID,
    exception: Throwable,
    list: List[GoldenListElem1],
    array: Array[Long],
    vector: Vector[GoldenListElem1],
    set: Set[String],
    either: Either[String, Boolean],
    tried: Try[GoldenListElem2],
    option: Option[Map[String, GoldenListElem2]]
)

final case class GoldenListElem1(id: String)
object GoldenListElem1 {
  implicit val codec: BinaryCodec[GoldenListElem1] = DerivedBinaryCodec.derive
}

sealed trait GoldenListElem2
object GoldenListElem2 {
  final case class First(elem: GoldenListElem1) extends GoldenListElem2

  @evolutionSteps(FieldMadeTransient("cached"))
  final case class Second(uuid: UUID, desc: Option[String], @transientField(None) cached: Option[String])
      extends GoldenListElem2

  @transientConstructor
  final case class Third(file: java.io.File) extends GoldenListElem2

  implicit val firstCodec: BinaryCodec[First]   = DerivedBinaryCodec.derive
  implicit val secondCodec: BinaryCodec[Second] = DerivedBinaryCodec.derive
  implicit val codec: BinaryCodec[GoldenListElem2] = DerivedBinaryCodec.derive
}

object GoldenModel {
  implicit val codec: BinaryCodec[GoldenModel] = DerivedBinaryCodec.derive
}
