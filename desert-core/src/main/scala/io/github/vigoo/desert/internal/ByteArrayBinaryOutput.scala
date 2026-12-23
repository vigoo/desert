package io.github.vigoo.desert.internal

import io.github.vigoo.desert.BinaryOutput

import java.util.Arrays

final class ByteArrayBinaryOutput(initialCapacity: Int = 128) extends BinaryOutput {
  private var buf: Array[Byte] = new Array[Byte](math.max(16, initialCapacity))
  private var pos: Int         = 0

  private def ensureCapacity(needed: Int): Unit = {
    val required = pos + needed
    if (required < 0) throw new OutOfMemoryError("ByteArrayBinaryOutput capacity overflow")
    if (required > buf.length) {
      var newLen = buf.length << 1
      if (newLen < required) newLen = required
      buf = Arrays.copyOf(buf, newLen)
    }
  }

  def size: Int = pos

  def toByteArray: Array[Byte] = Arrays.copyOf(buf, pos)

  def writeTo(target: BinaryOutput): Unit =
    if (pos > 0) target.writeBytes(buf, 0, pos)

  override def writeByte(value: Byte): Unit = {
    if (pos == buf.length) ensureCapacity(1)
    buf(pos) = value
    pos += 1
  }

  override def writeShort(value: Short): Unit = {
    ensureCapacity(2)
    val p = pos
    buf(p) = (value >>> 8).toByte
    buf(p + 1) = value.toByte
    pos = p + 2
  }

  override def writeInt(value: Int): Unit = {
    ensureCapacity(4)
    val p = pos
    buf(p) = (value >>> 24).toByte
    buf(p + 1) = (value >>> 16).toByte
    buf(p + 2) = (value >>> 8).toByte
    buf(p + 3) = value.toByte
    pos = p + 4
  }

  override def writeLong(value: Long): Unit = {
    ensureCapacity(8)
    val p = pos
    buf(p) = (value >>> 56).toByte
    buf(p + 1) = (value >>> 48).toByte
    buf(p + 2) = (value >>> 40).toByte
    buf(p + 3) = (value >>> 32).toByte
    buf(p + 4) = (value >>> 24).toByte
    buf(p + 5) = (value >>> 16).toByte
    buf(p + 6) = (value >>> 8).toByte
    buf(p + 7) = value.toByte
    pos = p + 8
  }

  override def writeFloat(value: Float): Unit =
    writeInt(java.lang.Float.floatToIntBits(value))

  override def writeDouble(value: Double): Unit =
    writeLong(java.lang.Double.doubleToLongBits(value))

  override def writeBytes(value: Array[Byte]): Unit = {
    val len = value.length
    if (len > 0) {
      ensureCapacity(len)
      System.arraycopy(value, 0, buf, pos, len)
      pos += len
    }
  }

  override def writeBytes(value: Array[Byte], start: Int, count: Int): Unit =
    if (count > 0) {
      ensureCapacity(count)
      System.arraycopy(value, start, buf, pos, count)
      pos += count
    }

  override def writeVarInt(value: Int, optimizeForPositive: Boolean = false): Unit = {
    val v = if (optimizeForPositive) value else (value << 1) ^ (value >> 31)
    if ((v & ~0x7f) == 0) {
      if (pos == buf.length) ensureCapacity(1)
      buf(pos) = v.toByte
      pos += 1
    } else if ((v & ~0x3fff) == 0) {
      ensureCapacity(2)
      val p = pos
      buf(p) = ((v & 0x7f) | 0x80).toByte
      buf(p + 1) = (v >>> 7).toByte
      pos = p + 2
    } else if ((v & ~0x1fffff) == 0) {
      ensureCapacity(3)
      val p = pos
      buf(p) = ((v & 0x7f) | 0x80).toByte
      buf(p + 1) = ((v >>> 7) | 0x80).toByte
      buf(p + 2) = (v >>> 14).toByte
      pos = p + 3
    } else if ((v & ~0x0fffffff) == 0) {
      ensureCapacity(4)
      val p = pos
      buf(p) = ((v & 0x7f) | 0x80).toByte
      buf(p + 1) = ((v >>> 7) | 0x80).toByte
      buf(p + 2) = ((v >>> 14) | 0x80).toByte
      buf(p + 3) = (v >>> 21).toByte
      pos = p + 4
    } else {
      ensureCapacity(5)
      val p = pos
      buf(p) = ((v & 0x7f) | 0x80).toByte
      buf(p + 1) = ((v >>> 7) | 0x80).toByte
      buf(p + 2) = ((v >>> 14) | 0x80).toByte
      buf(p + 3) = ((v >>> 21) | 0x80).toByte
      buf(p + 4) = (v >>> 28).toByte
      pos = p + 5
    }
  }
}
