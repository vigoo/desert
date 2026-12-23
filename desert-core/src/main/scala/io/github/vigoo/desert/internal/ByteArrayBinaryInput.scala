package io.github.vigoo.desert.internal

import io.github.vigoo.desert.{BinaryInput, DesertException, DesertFailure}

import java.util.Arrays

final class ByteArrayBinaryInput(data: Array[Byte], startOffset: Int, endOffset: Int) extends BinaryInput {
  def this(data: Array[Byte]) = this(data, 0, data.length)

  private var pos: Int = startOffset

  @inline private def checkRemaining(count: Int): Unit =
    if (endOffset - pos < count) throw new DesertException(DesertFailure.InputEndedUnexpectedly())

  override def readByte(): Byte = {
    if (pos >= endOffset) throw new DesertException(DesertFailure.InputEndedUnexpectedly())
    val b = data(pos)
    pos += 1
    b
  }

  override def readShort(): Short = {
    checkRemaining(2)
    val p = pos
    val v = (((data(p) & 0xff) << 8) | (data(p + 1) & 0xff)).toShort
    pos = p + 2
    v
  }

  override def readInt(): Int = {
    checkRemaining(4)
    val p = pos
    val v = ((data(p) & 0xff) << 24) |
      ((data(p + 1) & 0xff) << 16) |
      ((data(p + 2) & 0xff) << 8) |
      (data(p + 3) & 0xff)
    pos = p + 4
    v
  }

  override def readLong(): Long = {
    checkRemaining(8)
    val p = pos
    val v = ((data(p).toLong & 0xffL) << 56) |
      ((data(p + 1).toLong & 0xffL) << 48) |
      ((data(p + 2).toLong & 0xffL) << 40) |
      ((data(p + 3).toLong & 0xffL) << 32) |
      ((data(p + 4).toLong & 0xffL) << 24) |
      ((data(p + 5).toLong & 0xffL) << 16) |
      ((data(p + 6).toLong & 0xffL) << 8) |
      (data(p + 7).toLong & 0xffL)
    pos = p + 8
    v
  }

  override def readFloat(): Float =
    java.lang.Float.intBitsToFloat(readInt())

  override def readDouble(): Double =
    java.lang.Double.longBitsToDouble(readLong())

  override def readBytes(count: Int): Array[Byte] = {
    if (count < 0) throw new DesertException(DesertFailure.InputEndedUnexpectedly())
    checkRemaining(count)
    if (count == 0) Array.emptyByteArray
    else {
      val p = pos
      pos = p + count
      Arrays.copyOfRange(data, p, p + count)
    }
  }

  override def readVarInt(optimizeForPositive: Boolean): Int = {
    if (pos >= endOffset) throw new DesertException(DesertFailure.InputEndedUnexpectedly())
    val b0 = data(pos)
    pos += 1
    var r = b0 & 0x7f
    if ((b0 & 0x80) != 0) {
      val b1 = readByte()
      r |= (b1 & 0x7f) << 7
      if ((b1 & 0x80) != 0) {
        val b2 = readByte()
        r |= (b2 & 0x7f) << 14
        if ((b2 & 0x80) != 0) {
          val b3 = readByte()
          r |= (b3 & 0x7f) << 21
          if ((b3 & 0x80) != 0) {
            val b4 = readByte()
            r |= (b4 & 0x7f) << 28
          }
        }
      }
    }
    if (optimizeForPositive) r else (r >>> 1) ^ -(r & 1)
  }
}
