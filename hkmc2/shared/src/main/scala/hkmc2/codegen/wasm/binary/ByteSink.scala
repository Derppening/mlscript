package hkmc2
package codegen
package wasm
package binary

import hkmc2.utils.*, shorthands.*

import scala.collection.immutable.ArraySeq
import scala.collection.mutable

/** An append-only buffer of bytes with the primitive encodings of the WebAssembly binary format: LEB128 integers,
  * little-endian IEEE 754 floats, UTF-8 names, length-prefixed vectors and size-prefixed sections.
  */
final class ByteSink:
  private val buf = new mutable.ArrayBuilder.ofByte

  /** Appends the low 8 bits of `b`. */
  def byte(b: Int): Unit = buf.addOne(b.toByte)

  def bytes(bs: ArraySeq[Byte]): Unit = buf.addAll(bs)

  /** Appends `value` as an unsigned LEB128 `u32`. Values outside `[0, 2^31)` are rejected, as no count or index of
    * this backend can reach them.
    */
  def u32(value: Int): Unit =
    if value < 0 then lastWords(s"u32 value out of range: $value")
    var rest = value
    while
      val low = rest & 0x7f
      rest >>>= 7
      byte(if rest == 0 then low else low | 0x80)
      rest != 0
    do ()

  /** Appends `value` as a signed LEB128 `s32`. */
  def s32(value: Int): Unit = signed(value.toLong)

  /** Appends `value` as a signed LEB128 `s33`, the encoding of type indices in block types and heap types. */
  def s33(value: Long): Unit =
    if value < -(1L << 32) || value >= (1L << 32) then lastWords(s"s33 value out of range: $value")
    signed(value)

  /** Appends `value` as a signed LEB128 `s64`. */
  def s64(value: Long): Unit = signed(value)

  private def signed(value: Long): Unit =
    var rest = value
    while
      val low = (rest & 0x7f).toInt
      rest >>= 7
      // * The encoding ends once the remaining bits are a sign extension of the sign bit (bit 6) of the last group.
      val done = (rest == 0 && (low & 0x40) == 0) || (rest == -1 && (low & 0x40) != 0)
      byte(if done then low else low | 0x80)
      !done
    do ()

  /** Appends the IEEE 754 bit pattern `bits` of an `f32` in little-endian order. */
  def f32(bits: Int): Unit = littleEndian(bits.toLong, 4)

  /** Appends the IEEE 754 bit pattern `bits` of an `f64` in little-endian order. */
  def f64(bits: Long): Unit = littleEndian(bits, 8)

  private def littleEndian(bits: Long, size: Int): Unit =
    (0 until size).foreach(i => byte((bits >>> (8 * i)).toInt))

  /** Appends `s` as a name: its UTF-8 encoding, prefixed by the encoding's length. A name must be a sequence of
    * Unicode scalar values, so a lone surrogate is rejected.
    */
  def name(s: Str): Unit =
    val utf8 = ByteSink()
    var i = 0
    while i < s.length do
      val c = s.charAt(i)
      val codePoint =
        if Character.isHighSurrogate(c) && i + 1 < s.length && Character.isLowSurrogate(s.charAt(i + 1)) then
          i += 1
          Character.toCodePoint(c, s.charAt(i))
        else if Character.isSurrogate(c) then lastWords(s"Name contains a lone surrogate: ${s.toList}")
        else c.toInt
      if codePoint < 0x80 then utf8.byte(codePoint)
      else if codePoint < 0x800 then
        utf8.byte(0xc0 | (codePoint >> 6))
        utf8.byte(0x80 | (codePoint & 0x3f))
      else if codePoint < 0x10000 then
        utf8.byte(0xe0 | (codePoint >> 12))
        utf8.byte(0x80 | ((codePoint >> 6) & 0x3f))
        utf8.byte(0x80 | (codePoint & 0x3f))
      else
        utf8.byte(0xf0 | (codePoint >> 18))
        utf8.byte(0x80 | ((codePoint >> 12) & 0x3f))
        utf8.byte(0x80 | ((codePoint >> 6) & 0x3f))
        utf8.byte(0x80 | (codePoint & 0x3f))
      i += 1
    val encoded = utf8.result
    u32(encoded.length)
    bytes(encoded)

  /** Appends a vector: the number of `items`, then each item as written by `item`. */
  def vec[A](items: Seq[A])(item: A => Unit): Unit =
    u32(items.length)
    items.foreach(item)

  /** Appends the bytes written by `content`, prefixed by their number as a `u32`. */
  def sized(content: ByteSink => Unit): Unit =
    val inner = ByteSink()
    content(inner)
    val encoded = inner.result
    u32(encoded.length)
    bytes(encoded)

  /** Appends a section with the given section id, whose contents are written by `content`. */
  def section(id: Int)(content: ByteSink => Unit): Unit =
    byte(id)
    sized(content)

  /** The bytes appended so far. */
  def result: ArraySeq[Byte] = ArraySeq.unsafeWrapArray(buf.result())
end ByteSink
