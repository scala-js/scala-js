/*
 * Scala.js (https://www.scala-js.org/)
 *
 * Copyright EPFL.
 *
 * Licensed under Apache License 2.0
 * (https://www.apache.org/licenses/LICENSE-2.0).
 *
 * See the NOTICE file distributed with this work for
 * additional information regarding copyright ownership.
 */

package java.lang

/** 128-bit integer.
 *
 *  For details about the implementation, see the references and proofs in `RuntimeLong`.
 *  It's the same, just twice as big.
 */
@inline
private[lang] final class Int128(val lo: scala.Long, val hi: scala.Long) {
  @inline
  override def equals(that: Any): scala.Boolean = that match {
    case that: Int128 => this == that
    case _            => false
  }

  @inline
  override def hashCode(): Int =
    Long.hashCode(lo) ^ Long.hashCode(hi)

  @inline
  def ==(that: Int128): scala.Boolean =
    ((this.lo ^ that.lo) | (this.hi ^ that.hi)) == 0L

  @inline
  def !=(that: Int128): scala.Boolean =
    !(this == that)

  @inline
  def <<(n: Int): Int128 = {
    if ((n & 64) == 0)
      Int128(lo << n, lo >>> 1 >>> (63 - n) | (hi << n))
    else
      Int128(0, lo << n)
  }

  /** Same as `this << n`, but assumes `0 <= n < 64`.
   *
   *  Avoids one branch if we know that the above holds.
   */
  @inline
  def shlLessThan64(n: Int): Int128 =
    Int128(lo << n, lo >>> 1 >>> (63 - n) | (hi << n))

  @inline
  def >>>(n: Int): Int128 = {
    if ((n & 64) == 0)
      Int128((lo >>> n) | (hi << 1 << (63 - n)), hi >>> n)
    else
      Int128(hi >>> n, 0)
  }

  /** Same as `this >>> n`, but assumes `0 <= n < 64`.
   *
   *  Avoids one branch if we know that the above holds.
   */
  @inline
  def shrLessThan64(n: Int): Int128 =
    Int128((lo >>> n) | (hi << 1 << (63 - n)), hi >>> n)

  /** Same as `this >>> n`, but assumes `64 <= n < 128`.
   *
   *  Avoids one branch if we know that the above holds.
   */
  @inline
  def shrMoreThan64(n: Int): Int128 =
    Int128(hi >>> n, 0)

  @inline
  def +(that: Int128): Int128 = {
    val lo = this.lo + that.lo
    val hi = this.hi + that.hi + Integer.toUnsignedLong(Boolean.toInt(Long.unsigned_<(lo, this.lo)))
    Int128(lo, hi)
  }

  @inline
  def -(that: Int128): Int128 = {
    val lo = this.lo - that.lo
    val hi = this.hi - that.hi - Integer.toUnsignedLong(Boolean.toInt(Long.unsigned_>(lo, this.lo)))
    Int128(lo, hi)
  }

  @inline
  def numberOfLeadingZeros: Int =
    if (hi != 0L) Long.numberOfLeadingZeros(hi)
    else 64 + Long.numberOfLeadingZeros(lo)

  @inline
  override def toString(): String = {
    // For debug only
    var result = "0x"
    val hiStr = Long.toUnsignedString(hi, 16)
    val loStr = Long.toUnsignedString(lo, 16)
    "0x" + "0".repeat(16 - hiStr.length()) + hiStr + "0".repeat(16 - loStr.length()) + loStr
  }
}

private[lang] object Int128 {
  @inline
  def apply(lo: scala.Long, hi: scala.Long): Int128 =
    new Int128(lo, hi)

  @inline
  def fromUnsignedLong(lo: scala.Long): Int128 =
    new Int128(lo, 0L)

  /** Computes the full 128-bit product of the two unsigned 64-bit integers given. */
  @inline
  def unsignedMultiplyFull(a: scala.Long, b: scala.Long): Int128 = {
    val lo = a * b
    val hi = Math.unsignedMultiplyHigh(a, b)
    Int128(lo, hi)
  }
}
