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

package java
package lang

import scala.scalajs.js
import js.Dynamic.{global => g}

import scala.scalajs.LinkingInfo
import scala.scalajs.LinkingInfo.ESVersion

object Math {
  final val E = 2.718281828459045
  final val PI = 3.141592653589793
  final val TAU = 6.283185307179586

  @inline private def assumingES6: scala.Boolean =
    LinkingInfo.esVersion >= ESVersion.ES2015

  @inline def abs(a: scala.Int): scala.Int = {
    // Hacker's Delight, Section 2-4
    val sign = a >> 31
    (a ^ sign) - sign
  }

  // RuntimeLong intrinsic
  @inline def abs(a: scala.Long): scala.Long = {
    val sign = a >> 63
    (a ^ sign) - sign
  }

  @inline def abs(a: scala.Float): scala.Float =
    throw new Error("Stub filled in by the compiler")

  @inline def abs(a: scala.Double): scala.Double =
    throw new Error("Stub filled in by the compiler")

  @inline def max(a: scala.Int, b: scala.Int): scala.Int = if (a > b) a else b
  @inline def max(a: scala.Long, b: scala.Long): scala.Long = if (a > b) a else b

  @inline def max(a: scala.Float, b: scala.Float): scala.Float =
    throw new Error("Stub filled in by the compiler")

  @inline def max(a: scala.Double, b: scala.Double): scala.Double =
    throw new Error("Stub filled in by the compiler")

  @inline def min(a: scala.Int, b: scala.Int): scala.Int = if (a < b) a else b
  @inline def min(a: scala.Long, b: scala.Long): scala.Long = if (a < b) a else b

  @inline def min(a: scala.Float, b: scala.Float): scala.Float =
    throw new Error("Stub filled in by the compiler")

  @inline def min(a: scala.Double, b: scala.Double): scala.Double =
    throw new Error("Stub filled in by the compiler")

  @inline def clamp(value: scala.Long, min: scala.Int, max: scala.Int): scala.Int = {
    if (min > max)
      throw new IllegalArgumentException(s"$min > $max")

    if (value < min.toLong) min
    else if (value > max.toLong) max
    else value.toInt
  }

  @inline def clamp(value: scala.Long, min: scala.Long, max: scala.Long): scala.Long = {
    if (min > max)
      throw new IllegalArgumentException(s"$min > $max")

    if (value < min) min
    else if (value > max) max
    else value
  }

  @inline def clamp(value: scala.Double, min: scala.Double, max: scala.Double): scala.Double = {
    if (!(min < max)) // in particular, true if either bound is NaN
      validateClampSlowPath(min, max)

    this.max(min, this.min(max, value))
  }

  @inline def clamp(value: scala.Float, min: scala.Float, max: scala.Float): scala.Float = {
    if (!(min < max)) // in particular, true if either bound is NaN
      validateClampSlowPath(min.toDouble, max.toDouble)

    this.max(min, this.min(max, value))
  }

  private def validateClampSlowPath(min: scala.Double, max: scala.Double): Unit = {
    if (min != max || (min.equals(+0.0) && max.equals(-0.0))) {
      val msg = {
        if (Double.isNaN(min)) "min is NaN"
        else if (Double.isNaN(max)) "max is NaN"
        else s"$min > $max"
      }
      throw new IllegalArgumentException(msg)
    }
  }

  def IEEEremainder(f1: scala.Double, f2: scala.Double): scala.Double = {
    /* Inspired by the algorithm of fdlibm:
     * https://github.com/freemint/fdlibm/blob/46a0b20e7094cb2946be02f905a6bdea9933cf29/e_remainder.c
     *
     * Dramatically simplified and reorganized to use fewer branches and
     * fewer bit manipulations (none on JS).
     */

    val p = abs(f2)
    val x = abs(f1) % (p + p) // now x < 2p; works even if p+p overflows

    /* fmod, aka %, returns NaN in exactly the same cases as IEEEremainder.
     * We will let it propagate without explicitly testing for it.
     */

    /* We'll need `x - p` in a val more often than not.
     * Compute it ahead of the branches to reduce code size.
     */
    val xMp = x - p

    val res = if (p < 2.0 * Double.MIN_NORMAL) {
      // Unlikely branch (p is tiny); here we know that x + x cannot overflow
      if (x + x > p) {
        if (xMp + xMp >= p)
          xMp - p
        else
          xMp
      } else {
        x
      }
    } else {
      // Here we know that 0.5 * p is exact (it can be Infinity)
      val pHalf = 0.5 * p
      if (x > pHalf) {
        if (xMp >= pHalf)
          xMp - p
        else
          xMp
      } else {
        x
      }
    }

    // Invert the sign of the result if the original `f1` was negative
    if (LinkingInfo.isWebAssembly) {
      // Do this in a branchless way by manipulating bits
      val signBit = scala.Long.MinValue
      Double.longBitsToDouble(
          Double.doubleToRawLongBits(res) ^ (Double.doubleToRawLongBits(f1) & signBit))
    } else {
      // On JS, the 3 bit conversions are not that cheap; stay in Double land
      if (f1 == 0.0) {
        /* In this case, res can only be NaN (if p is NaN) or +0.0 (otherwise).
         * `f1 - +0.0` is an identity (returns f1) and `f1 - NaN` is NaN.
         */
        f1 - res
      } else {
        if (f1 < 0.0)
          -res
        else
          res
      }
    }
  }

  @inline def ceil(a: scala.Double): scala.Double =
    throw new Error("Stub filled in by the compiler")

  @inline def floor(a: scala.Double): scala.Double =
    throw new Error("Stub filled in by the compiler")

  // Wasm intrinsic
  def rint(a: scala.Double): scala.Double = {
    /* We apply the technique described in Section II of
     *   Claude-Pierre Jeannerod, Jean-Michel Muller, Paul Zimmermann.
     *   On various ways to split a floating-point number.
     *   ARITH 2018 - 25th IEEE Symposium on Computer Arithmetic,
     *   Jun 2018, Amherst (MA), United States.
     *   pp.53-60, 10.1109/ARITH.2018.8464793. hal-01774587v2
     * available at
     *   https://hal.inria.fr/hal-01774587v2/document
     * with β = 2, p = 53, and C = 2^(p-1) = 2^52.
     *
     * That is only valid for values x <= 2^52. Fortunately, all values that
     * are >= 2^52 are already integers, so we can return them as is.
     *
     * We cannot use "the 1.5 trick" with C = 2^(p-1) + 2^(p-2) to handle
     * negative numbers, because that would further reduce the range of valid
     * `x` to maximum 2^51, although we actually need it up to 2^52. Therefore,
     * we have a separate branch for negative numbers. This also allows to
     * gracefully deal with the fact that we need to return -0.0 for values in
     * the range [-0.5,-0.0).
     */
    val C = 4503599627370496.0 // 2^52
    if (a > 0) {
      if (a >= C) a
      else (C + a) - C
    } else if (a < 0) {
      // do not "optimize" as `C - (C - a)`, as it would return +0.0 where it should return -0.0
      if (a <= -C) a
      else -((C - a) - C)
    } else {
      // Handling zeroes here avoids the need to distinguish +0.0 from -0.0
      a // 0.0, -0.0 and NaN
    }
  }

  @inline def round(a: scala.Float): scala.Int = {
    LinkingInfo.linkTimeIf(LinkingInfo.isWebAssembly) {
      // Round to even with the rint intrinsic, then saturate and turn NaN into 0 with toInt
      val roundedEven = rint(a.toDouble).toFloat
      val intVal = roundedEven.toInt

      /* We need to break ties towards +Infinity instead of to-even.
       * Add 1 if we had a tie-break that rounded downwards.
       *
       * The subtraction is always exact: the difference between a floating
       * point value and the nearest integer is always a floating point value.
       *
       * The condition should be predictably false, so we use a test instead of
       * unconditionally doing `intVal + Boolean.toInt(<condition>)`.
       *
       * The condition is always false in saturating cases, so +1 does not overflow.
       */
      if (a - roundedEven == 0.5f)
        intVal + 1
      else
        intVal
    } {
      js.Math.round(a.toDouble).toInt
    }
  }

  @inline def round(a: scala.Double): scala.Long = {
    LinkingInfo.linkTimeIf(LinkingInfo.isWebAssembly) {
      // See round(Float)
      val roundedEven = rint(a)
      val longVal = roundedEven.toLong
      if (a - roundedEven == 0.5)
        longVal + 1L
      else
        longVal
    } {
      js.Math.round(a).toLong
    }
  }

  @inline def sqrt(a: scala.Double): scala.Double =
    throw new Error("Stub filled in by the compiler")

  /* --- BEGIN fma, ported from Go, under a BSD-style license -----------------
   *
   * https://github.com/golang/go/blob/eb0f49bc956748d26120444f14adfc6fad77e18e/src/math/fma.go
   * License: https://github.com/golang/go/blob/eb0f49bc956748d26120444f14adfc6fad77e18e/LICENSE
   *
   * In Go, shifts do not wrap their shift amount. In `x shift n`, if `n` is at
   * least the bit width of `x`, all bits are shifted out. When porting to
   * Scala, we had to adjust several things to work with the wrapping semantics.
   *
   * Many things were rewritten for clarity, and to remove some more branches.
   */

  @noinline
  def fma(x: scala.Double, y: scala.Double, z: scala.Double): scala.Double = {
    // Keeps only the `n & 63` least significant bits of `x`; the msb's are set to 0
    @inline
    def lsbs(x: scala.Long, n: Int): scala.Long = x & ((1L << n) - 1L)

    // 1L if x == 0L, 0L otherwise
    @inline
    def iszero(x: scala.Long): scala.Long =
      Integer.toUnsignedLong(Boolean.toInt(x == 0L))

    // 1L if x != 0L, 0L otherwise
    @inline
    def nonzero(x: scala.Long): scala.Long =
      Integer.toUnsignedLong(Boolean.toInt(x != 0L))

    /* Compresses the bottom n+1 bits of the two-word value into a single sticky bit.
     * n is interpreted as unsigned.
     *
     * The result is equal to the value shifted to the right by n, except the
     * result's 0th bit is set to the bitwise OR of the bottom n+1 bits.
     *
     * This function does *not* wrap `n` mod 128. If n >= 128, all the bits are
     * shifted out, and only the sticky bit is left.
     */
    @inline
    def shrCompress128(u: Int128, n: Int): Int128 = {
      if (Integer.unsigned_<(n, 64)) {
        val sticky = nonzero(lsbs(u.lo, n))
        val r = u.shrLessThan64(n)
        Int128(r.lo | sticky, r.hi)
      } else if (Integer.unsigned_<(n, 128)) {
        shrCompress128ForNBetween64And128(u, n)
      } else {
        Int128(nonzero(u.lo | u.hi), 0L)
      }
    }

    @inline
    def shrCompress128ForNBetween64And128(u: Int128, n: Int): Int128 = {
      val sticky = nonzero(lsbs(u.hi, n) | u.lo)
      val r = u.shrMoreThan64(n)
      Int128(r.lo | sticky, r.hi)
    }

    // scalastyle:off return

    import IntFloatBits.Bits64._

    val bx = Double.doubleToRawLongBits(x)
    val by = Double.doubleToRawLongBits(y)
    val bz = Double.doubleToRawLongBits(z)

    // First handle all the cases where at least one input is a special
    if (Double.isSpecialBitPattern(bx) || Double.isSpecialBitPattern(by)) {
      // x or y is a special, therefore the product is always exact
      return x * y + z
    }
    if (Double.isSpecialBitPattern(bz)) {
      // x and y are finite and non-zero; their real product is therefore finite and non-zero
      return if (z == 0.0) {
        // Adding +0.0 or -0.0 to a finite, non-zero value has no effect -> return the product
        x * y
      } else {
        // Adding z ∈ {+Inf, -Inf, NaN} to a finite value always results in z
        z
      }
    }

    /* Now all inputs are finite and non-zero.
     * Hence, the intermediate real product is also finite and non-zero.
     */

    // Decode x and y into sign, exponent, mantissa.
    val (xs, xe, xm) = decodeFloatBits(bx)
    val (ys, ye, ym) = decodeFloatBits(by)

    /* Compute product p = x*y as sign, exponent, two-word mantissa.
     * Start with exponent. "is normal" bit isn't subtracted yet.
     * pm is the double-word mantissa for the product p.
     * Shift left to leave top bit in product.
     * Effectively shifts the 106-bit product to the left by 21.
     */
    var ps = xs ^ ys // product sign
    var pe = xe + ye - bias + 1
    var pm = Int128.unsignedMultiplyFull(xm << 10, ym << 11)

    // Normalize the leading 1 to bit 126
    val is126zero = (~pm.hi >>> (126 - 64)).toInt & 1
    pm = pm.shlLessThan64(is126zero)
    pe -= is126zero

    // Decode z and also align its mantissa so that bit 126 is the leading 1
    val zorig = decodeFloatBits(bz)
    var zs = zorig._1
    var ze = zorig._2
    var zm = Int128(0L, zorig._3 << 10)

    /* Swap addition operands so |p| >= |z|
     * Note that `zm.lo == 0L`, so pm < zm iff pm.hi < zm.hi.
     */
    if (pe < ze || (pe == ze && Long.unsigned_<(pm.hi, zm.hi))) {
      val z = (zs, ze, zm)
      val p = (ps, pe, pm)
      ps = z._1
      pe = z._2
      pm = z._3
      zs = p._1
      ze = p._2
      zm = p._3
    }

    // Align significands
    zm = shrCompress128(zm, pe - ze)

    /* Before the above operation, zm and pm had a 1 at their bit 126.
     * Therefore, now pm == zm implies pe == ze.
     */

    // Compute resulting significands, normalizing if necessary.
    var m = if (ps == zs) {
      // Adding pm + zm
      val pm_plus_zm = pm + zm
      val carry = (pm_plus_zm.hi >>> 63).toInt
      pe -= (carry ^ 1)
      shrCompress128ForNBetween64And128(pm_plus_zm, 64 + carry).lo
    } else {
      // Subtracting pm - zm
      val pm_minus_zm = pm - zm
      val nz = pm_minus_zm.numberOfLeadingZeros
      if (nz == 128) {
        /* pm_minus_zm == 0. Therefore, pm == zm, and that implies pe == ze.
         * However we have ps != zs in this branch.
         * That means p == -z, so their sum is an exact 0.
         * It must be a positive 0, because neither operand is zero.
         */
        return +0.0
      }
      pe -= nz
      val shifted = pm_minus_zm << (nz - 1)
      shifted.hi | nonzero(shifted.lo)
    }

    // We've got our (compressed) result. Now we need to over/underflow and round.

    val signBit = Integer.toUnsignedLong(ps) << 63

    if (pe < 0 || pe > 2 * bias - 1) { // single range test
      // Underflow or overflow (slow path)

      if (Integer.unsigned_<(pe, -54)) {
        // Complete underflow or overflow
        val bits = if (pe < 0) 0L else Double.PosInfinityBits
        return Double.longBitsToDouble(signBit | bits)
      }

      // Gradual underflow -> denormalize m and fall through
      val n = -pe
      m = (m >>> n) | nonzero(lsbs(m, n)) // shift and compress
      pe = 0
    }

    /* Round to nearest, ties to even
     *
     * At this point, m looks like this:
     *   0 mm..mm r sssssssss
     *   1   53   1     9
     * where r is the rounding bit, and the 9 s'es are the sticky part.
     *
     * By adding (1L << 9), we achieve the following:
     * - if r is 0, nothing changes to the mm..mm part
     * - if r is 1, we add 1 to the mm..mm part
     * and by shifting by >>> 10, we align mm..mm to the 53 lsb's.
     *
     * However, that rounds up on a tie. We may have to round back down to even.
     * There is a tie iff `r sssssssss == 1 000000000`, i.e., iff
     * `r sssssssss ^ 1 000000000 == 0`. The iszero(...) incantation detects
     * exactly that case.
     * - If we are on a tie, iszero(...) = 1, so ~iszero(...) is 111...1110,
     *   hence & ~iszero(...) clears the lsb. If it was 0, nothing happens,
     *   which is fine because we rounded up to an even. If it was 1, it gets
     *   cleared, which fixes to rounding *down* to an even.
     * - If we are not a tie, iszero(...) = 0, so ~iszero(...) is 111...1111,
     *   hence & ~iszero(...) is a no-op, as desired.
     *
     * ---
     *
     * Notice that rounding up when mm..mm is already 11..11 will carry to
     * bit 63, giving 1 00..00. Shifting that by 10 will end up in the
     * situation
     *   0 00000000010 0000...000
     *   1     11          52
     * where we will add *2* to `pe` in the final step (instead of 1).
     * This is exactly as desired, as it resets the mantissa to 0 but moves
     * the whole value into the next binade.
     * This even works for rounding up to Infinity.
     */
    m = ((m + (1L << 9)) >>> 10) & ~iszero(lsbs(m, 10) ^ (1L << 9))

    /* Combine the exponent and the mantissa.
     * We must use a +. The exponent is 1 too low so far, and the mantissa
     * still has its implicit leading 1. The addition transfers that leading
     * 1 to the exponent, as desired.
     * In subnormal cases, m does not have the leading 1 anymore, so the
     * resulting exponent stays 0.
     */
    val absResultBits = (Integer.toUnsignedLong(pe) << mbits) + m

    Double.longBitsToDouble(signBit | absResultBits)

    // scalastyle:on return
  }

  @noinline
  def fma(x: scala.Float, y: scala.Float, z: scala.Float): scala.Float = {
    /* Because Float has a 24-bit significand and exponent in [-149, 127], the
     * product of two finite Floats has at most a 48-bit significand and
     * exponent in [-298, 255], which is always exact in Double.
     */
    val p = x.toDouble * y.toDouble
    val zf = z.toDouble
    val s = p + zf

    /* p+zf performs one 53-bit rounding, and a naive conversion to Float
     * performs a second. Specifically, if the true value of p + zf is slightly
     * off the midpoint between two Floats, p + zf in Double can round onto
     * that exact Float midpoint, and the subsequent Float round-to-even
     * conversion may round in the wrong direction. We implement round-to-odd
     * per Boldo & Melquiond to counteract this.
     */

    val FloatMantissaBits = 23
    val DoubleMantissaBits = 52

    /* The only values of s for which the Double->Float rounding can go
     * wrong are the exact midpoints between two Floats. (Float64 rounding
     * can land on such a midpoint, but can never cross one.) A Double can
     * represent such a midpoint by keeping the most significant
     * (FloatMantissaBits + 1) bits of the Double mantissa and zeroing the
     * rest.
     *
     * The converse isn't true: every Float value also has these low bits
     * zeroed, as do some values outside the Float range. Hence, s is only
     * maybe a midpoint. Applying the round-to-odd fixup to these other values
     * is unnecessary but harmless.
     */
    val midpointZeroBits = DoubleMantissaBits - (FloatMantissaBits + 1)

    /* This computation may be wrong for inf and NaN, but we speculate that s is
     * not inf or NaN and check for those only in the unlikely case
     * maybeMidpoint is true.
     */
    val sBits = Double.doubleToRawLongBits(s)
    val maybeMidpoint = (sBits & ((1L << midpointZeroBits) - 1)) == 0
    val doubleResult = if (maybeMidpoint && Double.isFiniteBitPattern(sBits)) {
      /* s is even, so we need to nudge s to perform round-to-odd.
       * Compute the exact round-off error for the p+zf addition using Fast2Sum.
       */
      val err =
        if (abs(p) < abs(zf)) (zf - s) + p // (hi, lo) = (zf, p)
        else (p - s) + zf // (hi, lo) = (p, zf)
      if (err != 0.0) {
        /* Nudge s by one Double ULP toward odd. Choose the odd
         * neighbor in the direction of err to keep s on the same side
         * of the midpoint as the true value of p + zf.
         */
        val nudgedSBits =
          if ((err > 0.0) == (s > 0.0)) sBits | 1L
          else sBits - 1L
        Double.longBitsToDouble(nudgedSBits)
      } else {
        s
      }
    } else {
      s
    }

    doubleResult.toFloat
  }

  // --- END fma, ported from Go, under a BSD-style license -------------------

  @inline def pow(a: scala.Double, b: scala.Double): scala.Double = js.Math.pow(a, b)

  @inline def exp(a: scala.Double): scala.Double = js.Math.exp(a)
  @inline def log(a: scala.Double): scala.Double = js.Math.log(a)

  @inline def log10(a: scala.Double): scala.Double = {
    if (assumingES6 || !Utils.isUndefined(g.Math.log10))
      js.Math.log10(a)
    else
      log(a) / 2.302585092994046
  }

  @inline def log1p(a: scala.Double): scala.Double = {
    if (assumingES6 || !Utils.isUndefined(g.Math.log1p))
      js.Math.log1p(a)
    else if (a == 0.0) a
    else log(a + 1)
  }

  @inline def sin(a: scala.Double): scala.Double = js.Math.sin(a)
  @inline def cos(a: scala.Double): scala.Double = js.Math.cos(a)
  @inline def tan(a: scala.Double): scala.Double = js.Math.tan(a)
  @inline def asin(a: scala.Double): scala.Double = js.Math.asin(a)
  @inline def acos(a: scala.Double): scala.Double = js.Math.acos(a)
  @inline def atan(a: scala.Double): scala.Double = js.Math.atan(a)
  @inline def atan2(y: scala.Double, x: scala.Double): scala.Double = js.Math.atan2(y, x)

  @inline def random(): scala.Double = js.Math.random()

  @inline def toDegrees(a: scala.Double): scala.Double = {
    /* According to
     * https://github.com/rust-lang/rust/blob/ba2a7d33741a7ade4dc78e5e335d60d358cd1749/library/core/src/num/f64.rs#L879-L885
     * the division gives the double value closest to the mathematical value of 180/π,
     * so this is the most accurate result we can get with a single multiplication.
     */
    a * (180.0 / PI)
  }

  @inline def toRadians(a: scala.Double): scala.Double = {
    /* According to
     * https://github.com/rust-lang/rust/blob/ba2a7d33741a7ade4dc78e5e335d60d358cd1749/library/core/src/num/f64.rs#L908-L914
     * the division gives the double value closest to the mathematical value of π/180,
     * so this is the most accurate result we can get with a single multiplication.
     */
    a * (PI / 180.0)
  }

  @inline def signum(a: scala.Double): scala.Double = {
    if (a > 0) 1.0
    else if (a < 0) -1.0
    else a
  }

  @inline def signum(a: scala.Float): scala.Float = {
    if (a > 0) 1.0f
    else if (a < 0) -1.0f
    else a
  }

  def cbrt(a: scala.Double): scala.Double = {
    if (assumingES6 || !Utils.isUndefined(g.Math.cbrt)) {
      js.Math.cbrt(a)
    } else {
      if (a == 0 || Double.isNaN(a) || Double.isInfinite(a)) {
        a
      } else {
        val sign = if (a < 0.0) -1.0 else 1.0
        val value = sign * a

        // Initial Approximation
        var x = 0.0
        var xi = pow(value, 0.3333333333333333)

        // Halley's Method (http://metamerist.com/cbrt/cbrt.htm)
        while (abs(x - xi) >= 1e-16) {
          x = xi
          val x3 = js.Math.pow(x, 3)
          val x3Plusa = x3 + value
          xi = x * (x3Plusa + value) / (x3Plusa + x3)
        }
        sign * xi
      }
    }
  }

  // Wasm intrinsic
  @inline
  def copySign(magnitude: scala.Double, sign: scala.Double): scala.Double =
    copySignGeneric(magnitude, sign)

  // Wasm intrinsic
  @inline
  def copySign(magnitude: scala.Float, sign: scala.Float): scala.Float =
    copySignGeneric(magnitude, sign)

  @inline
  private def copySignGeneric[I, F](magnitude: F, sign: F)(implicit ops: IntFloatBits[I, F]): F = {
    import ops._
    floatFromBits((floatToBits(magnitude) & ~signBit) | (floatToBits(sign) & signBit))
  }

  @inline
  def getExponent(f: scala.Float): Int =
    getExponentGeneric(f)

  @inline
  def getExponent(d: scala.Double): Int =
    getExponentGeneric(d)

  @inline
  private def getExponentGeneric[I, F](x: F)(implicit ops: IntFloatBits[I, F]): Int = {
    import ops._
    exponentOf(floatToBits(x)) - bias
  }

  @noinline
  def nextUp(a: scala.Double): scala.Double =
    nextUpGeneric(a)

  @noinline
  def nextUp(a: scala.Float): scala.Float =
    nextUpGeneric(a)

  @inline
  private def nextUpGeneric[I, F](a: F)(implicit ops: IntFloatBits[I, F]): F = {
    import ops._

    val bits = floatToBits(a)

    /* In most cases, we need to increment the integer value of the bits if it
     * is positive, and decrement it if it is negative, i.e.,
     *   bits + (if (bits >= 0) 1 else -1)
     * We do this in a branchless way with:
     */
    val newBits = bits + ((bits >> (bitSize - 1)) | one)

    /* Among the special cases, the above formula also works for +0.0,
     * MaxValue and NegativeInfinity.
     *
     * It does *not* work for:
     *
     * - the "largest" positive NaN -> -0.0
     * - -0.0                       -> the largest positive NaN
     * - PositiveInfinity           -> the smallest positive NaN
     * - the smallest negative NaN  -> NegativeInfinity
     *
     * We will detect these cases using `bits` and `newBits`.
     *
     * The last 3 give non-finite bit patterns. The first two are the only cases
     * of nextUp overall where the sign bit flips between `bits` and `newBits`.
     * We can turn this flipped bit into a non-finite bit pattern with
     *   magic = (bits ^ newBits) >> ebits
     *
     * So if `newBits | magic` has a finite bit pattern (which we can
     * efficiently test, even with RuntimeLong), we have a correct result.
     *
     * Otherwise, we know the input was -0.0, PositiveInfinity, any NaN value,
     * or (as an unfortunate side effect of the test) MaxValue. For these
     * cases, a clever combination of two floating point additions returns the
     * correct result.
     */

    if (isFiniteBitPattern(newBits | ((bits ^ newBits) >> ebits))) {
      // fast path
      floatFromBits(newBits)
    } else {
      // -fzero -> fminSubnormal ; NaN -> NaN ; finf -> finf ; fmax -> finf
      (a + a) + fminSubnormal
    }
  }

  @noinline
  def nextDown(a: scala.Double): scala.Double =
    nextDownGeneric(a)

  @noinline
  def nextDown(a: scala.Float): scala.Float =
    nextDownGeneric(a)

  @inline
  private def nextDownGeneric[I, F](a: F)(implicit ops: IntFloatBits[I, F]): F = {
    import ops._

    // Symmetric to nextUpGeneric

    val bits = floatToBits(a)
    val newBits = bits - ((bits >> (bitSize - 1)) | one)
    if (isFiniteBitPattern(newBits | ((bits ^ newBits) >> ebits))) {
      // fast path
      floatFromBits(newBits)
    } else {
      // fzero -> -fminSubnormal ; NaN -> NaN ; -finf -> -finf ; -fmax -> -finf
      (a + a) - fminSubnormal
    }
  }

  @noinline
  def nextAfter(a: scala.Double, b: scala.Double): scala.Double =
    nextAfterGeneric(a, b)

  @noinline
  def nextAfter(a: scala.Float, b: scala.Double): scala.Float =
    nextAfterGeneric(a, b)

  @inline
  def nextAfterGeneric[I, F](a: F, b: scala.Double)(implicit ops: IntFloatBits[I, F]): F = {
    import ops._

    val aDouble = toDouble(a)
    if (b > aDouble)
      nextUpGeneric(a) // inlined
    else if (b < aDouble)
      nextDownGeneric(a) // inlined
    else if (aDouble != aDouble)
      fnan
    else
      fromDoubleRound(b)
  }

  @noinline
  def scalb(d: scala.Double, scaleFactor: scala.Int): scala.Double =
    scalbGeneric(d, scaleFactor)

  @noinline
  def scalb(f: scala.Float, scaleFactor: scala.Int): scala.Float =
    scalbGeneric(f, scaleFactor)

  @inline
  def scalbGeneric[I, F](x: F, scaleFactor: scala.Int)(implicit ops: IntFloatBits[I, F]): F = {
    // scalastyle:off return

    import ops._

    // Constants
    val minEForSubnormalResult = -mbits - 1 // 1 additional bit for rounding up to MinPositiveValue
    val subnormalExpAdjustment = -minEForSubnormalResult + 1 // adjust range so that minE becomes 1
    val twoPowMinusAdjustment = fone / intToFloat(one << subnormalExpAdjustment) // exact division

    @inline def isNormalExponent(e: Int): scala.Boolean =
      inRangeIncl(e, 1, emask - 1)

    val bits = floatToBits(x)
    val e = exponentOf(bits)

    // First decode as if it is a normal input (fast path)
    var newE = e + scaleFactor
    val signAndMantissa = newIntBox(bits & (signBit | mmask))

    if (!isNormalExponent(e)) {
      // Special or subnormal input
      if (isSpecialBitPattern(bits)) {
        // All specials are returned as is (also acts as fast path for zeros)
        return x
      }
      // Normalize by shifting the leading 1 just out of the mantissa bits, and adjust newE to compensate
      val clz = ops.clz(bits & mmask)
      newE -= (clz - (bitSize - mbits))
      signAndMantissa() = (bits & signBit) | ((bits << (clz - (bitSize - mbits - 1))) & mmask)
    }

    /* newE may have overflown or underflown if `scaleFactor` is very large or
     * very small. That can only happen when the whole operation would overflow
     * or underflow. Moreover, if it does overflow or underflow, it cannot wrap
     * all the way around to a valid exponent (between minEForSubnormalResult
     * and maxE). Therefore, at this point, newE is in the range of valid
     * exponents if and only if `scalb` does not overflow nor underflow.
     */

    @inline def makeResult(finalNewE: Int, finalSignAndMantissa: I): F =
      floatFromBits((fromUnsignedInt32(finalNewE) << mbits) | finalSignAndMantissa)

    if (isNormalExponent(newE)) {
      // Normal result (fast path)
      makeResult(newE, signAndMantissa())
    } else if (inRangeIncl(newE, minEForSubnormalResult, 0)) {
      // Subnormal result - make a normal adjusted result, then multiply to correct and accurately round
      makeResult(newE + subnormalExpAdjustment, signAndMantissa()) * twoPowMinusAdjustment
    } else {
      /* Overflow (if scaleFactor >= 0) or underflow (if scaleFactor < 0).
       * - copy sign bit from `bits`.
       * - if the sign bit of scaleFactor is 1, we need 0 for the exponent;
       *   if it is 0, we need 0x7ff; use some bit magic to get that without branches.
       * - set mantissa bits to 0.
       */
      makeResult(((~scaleFactor) >> 31) & emask, signBit & bits)
    }

    // scalastyle:on return
  }

  @inline private def inRangeIncl(x: Int, min: Int, max: Int): scala.Boolean =
    Integer.unsigned_<=(x - min, max - min)

  @noinline
  def ulp(a: scala.Double): scala.Double =
    ulpGeneric(a)

  @noinline
  def ulp(a: scala.Float): scala.Float =
    ulpGeneric(a)

  @inline
  private def ulpGeneric[I, F](a: F)(implicit ops: IntFloatBits[I, F]): F = {
    import ops._

    val bits = floatToBits(a)
    val e = exponentOf(bits)
    if (inRangeIncl(e, mbits + 1, emask - 1)) {
      // fast path: normal result
      floatFromBits(fromUnsignedInt32(e - mbits) << mbits)
    } else if (e == 0) {
      // fast path for 0: subnormal input -> min subnormal result
      fminSubnormal
    } else if (e != emask) { // 0 < e < (mbits + 1), given the previous tests, but faster
      // normal input but subnormal result
      floatFromBits(one << (e - 1))
    } else {
      // NaN or Infinity
      floatFromBits(bits & ~signBit)
    }
  }

  def hypot(a: scala.Double, b: scala.Double): scala.Double = {
    if (assumingES6 || !Utils.isUndefined(g.Math.hypot)) {
      js.Math.hypot(a, b)
    } else {
      // http://en.wikipedia.org/wiki/Hypot#Implementation
      if (abs(a) == scala.Double.PositiveInfinity || abs(b) == scala.Double.PositiveInfinity) {
        scala.Double.PositiveInfinity
      } else if (Double.isNaN(a) || Double.isNaN(b)) {
        scala.Double.NaN
      } else if (a == 0 && b == 0) {
        0.0
      } else {
        // To Avoid Overflow and UnderFlow
        // calculate |x| * sqrt(1 - (y/x)^2) instead of sqrt(x^2 + y^2)
        val x = abs(a)
        val y = abs(b)
        val m = max(x, y)
        val t = min(x, y) / m
        m * sqrt(1 + t * t)
      }
    }
  }

  def expm1(a: scala.Double): scala.Double = {
    if (assumingES6 || !Utils.isUndefined(g.Math.expm1)) {
      js.Math.expm1(a)
    } else {
      // https://github.com/ghewgill/picomath/blob/master/javascript/expm1.js
      if (a == 0 || Double.isNaN(a))
        a
      // Power Series http://en.wikipedia.org/wiki/Power_series
      // for small values of a, exp(a) = 1 + a + (a*a)/2
      else if (abs(a) < 1e-5)
        a + 0.5 * a * a
      else
        exp(a) - 1.0
    }
  }

  def sinh(a: scala.Double): scala.Double = {
    if (assumingES6 || !Utils.isUndefined(g.Math.sinh)) {
      js.Math.sinh(a)
    } else {
      if (Double.isNaN(a) || a == 0.0 || abs(a) == scala.Double.PositiveInfinity) a
      else (exp(a) - exp(-a)) / 2.0
    }
  }

  def cosh(a: scala.Double): scala.Double = {
    if (assumingES6 || !Utils.isUndefined(g.Math.cosh)) {
      js.Math.cosh(a)
    } else {
      if (Double.isNaN(a))
        a
      else if (a == 0.0)
        1.0
      else if (abs(a) == scala.Double.PositiveInfinity)
        scala.Double.PositiveInfinity
      else
        (exp(a) + exp(-a)) / 2.0
    }
  }

  def tanh(a: scala.Double): scala.Double = {
    if (assumingES6 || !Utils.isUndefined(g.Math.tanh)) {
      js.Math.tanh(a)
    } else {
      if (Double.isNaN(a) || a == 0.0) {
        a
      } else if (abs(a) == scala.Double.PositiveInfinity) {
        signum(a)
      } else {
        // sinh(a) / cosh(a) =
        // 1 - 2 * (exp(-a)/ (exp(-a) + exp (a)))
        val expma = exp(-a)
        if (expma == scala.Double.PositiveInfinity) { // Infinity / Infinity
          -1.0
        } else {
          val expa = exp(a)
          val ret = expma / (expa + expma)
          1.0 - (2.0 * ret)
        }
      }
    }
  }

  private def intOverflow(): Nothing =
    throw new ArithmeticException("Integer overflow")

  private def longOverflow(): Nothing =
    throw new ArithmeticException("Long overflow")

  @inline
  def addExact(a: scala.Int, b: scala.Int): scala.Int = {
    /* Hacker's Delight, Section 2-13
     *
     * See the paragraph starting with
     *
     * > By choosing the second alternative in the first column, and the first
     * > alternative in the second column [...]
     *
     * We use the second alternative in the first column (addition)
     * with c = 0 (we have no incoming carry).
     */
    val res = a + b
    if (((res ^ a) & (res ^ b)) < 0)
      intOverflow()
    res
  }

  @inline
  def addExact(a: scala.Long, b: scala.Long): scala.Long = {
    /* Hacker's Delight, Section 2-13 (same as the Int overload)
     * With RuntimeLong, the computations of all the lo words in the overflow
     * check are dead-code eliminated.
     */
    val res = a + b
    if (((res ^ a) & (res ^ b)) < 0L)
      longOverflow()
    res
  }

  @inline
  def subtractExact(a: scala.Int, b: scala.Int): scala.Int = {
    /* Hacker's Delight, Section 2-13
     *
     * See the paragraph starting with
     *
     * > By choosing the second alternative in the first column, and the first
     * > alternative in the second column [...]
     *
     * We use the first alternative in the second column (subtraction)
     * with c = 0 (we have no incoming carry).
     */
    val res = a - b
    if (((a ^ b) & (res ^ a)) < 0)
      intOverflow()
    res
  }

  @inline
  def subtractExact(a: scala.Long, b: scala.Long): scala.Long = {
    /* Hacker's Delight, Section 2-13 (same as the Int overload)
     * With RuntimeLong, the computations of all the lo words in the overflow
     * check are dead-code eliminated.
     */
    val res = a - b
    if (((a ^ b) & (res ^ a)) < 0L)
      longOverflow()
    res
  }

  @inline
  def multiplyExact(a: scala.Int, b: scala.Int): scala.Int = {
    // Hacker's Delight, Section 2-13
    val full = multiplyFull(a, b)
    val res = full.toInt
    if ((full >>> 32).toInt != (res >> 31))
      intOverflow()
    res
  }

  @inline
  def multiplyExact(a: scala.Long, b: scala.Int): scala.Long = {
    /* Like multiplyExact(Long, Long), but note that b.toLong cannot be
     * Long.MinValue, so we avoid some checks.
     */
    val bLong = b.toLong
    val res = a * bLong
    if (a != 0 && res / a != bLong)
      longOverflow()
    res
  }

  @inline
  def multiplyExact(a: scala.Long, b: scala.Long): scala.Long = {
    /* Hacker's Delight, Section 2-13
     * We swap the role of a and b to match multiplyExact(Long, Int).
     */
    val res = a * b
    if ((a < 0 && b == scala.Long.MinValue) || (a != 0 && res / a != b))
      longOverflow()
    res
  }

  @inline
  def incrementExact(a: scala.Int): scala.Int = {
    if (a == Int.MaxValue)
      intOverflow()
    a + 1
  }

  @inline
  def incrementExact(a: scala.Long): scala.Long = {
    if (a == scala.Long.MaxValue)
      longOverflow()
    a + 1L
  }

  @inline
  def decrementExact(a: scala.Int): scala.Int = {
    if (a == Int.MinValue)
      intOverflow()
    a - 1
  }

  @inline
  def decrementExact(a: scala.Long): scala.Long = {
    if (a == scala.Long.MinValue)
      longOverflow()
    a - 1L
  }

  @inline
  def negateExact(a: scala.Int): scala.Int = {
    if (a == Int.MinValue)
      intOverflow()
    -a
  }

  @inline
  def negateExact(a: scala.Long): scala.Long = {
    if (a == scala.Long.MinValue)
      longOverflow()
    -a
  }

  @inline
  def toIntExact(a: scala.Long): scala.Int = {
    /* With RuntimeLong, the test only performs a shift and one int comparison
     * ((alo >> 31) != ahi). Comparing to bounds ahead of the extraction
     * would require 4 underlying int comparisons.
     */
    val res = a.toInt
    if (res.toLong != a)
      intOverflow()
    res
  }

  // RuntimeLong intrinsic
  @inline
  def multiplyFull(x: scala.Int, y: scala.Int): scala.Long =
    x.toLong * y.toLong

  @inline
  def multiplyHigh(x: scala.Long, y: scala.Long): scala.Long = {
    /* Hacker's Delight, Section 8-2, Figure 8-2,
     * where we have "inlined" all the variables used only once to help our
     * optimizer perform simplifications.
     */

    val x0 = x & 0xffffffffL
    val x1 = x >> 32
    val y0 = y & 0xffffffffL
    val y1 = y >> 32

    val t = x1 * y0 + ((x0 * y0) >>> 32)
    x1 * y1 + (t >> 32) + (((t & 0xffffffffL) + x0 * y1) >> 32)
  }

  @inline
  def unsignedMultiplyHigh(x: scala.Long, y: scala.Long): scala.Long = {
    /* Hacker's Delight, Section 8-2:
     * > For an unsigned version, simply change all the int declarations to unsigned.
     * In Scala, that means changing all the >> into >>>.
     */

    val x0 = x & 0xffffffffL
    val x1 = x >>> 32
    val y0 = y & 0xffffffffL
    val y1 = y >>> 32

    val t = x1 * y0 + ((x0 * y0) >>> 32)
    x1 * y1 + (t >>> 32) + (((t & 0xffffffffL) + x0 * y1) >>> 32)
  }

  @inline
  def floorDiv(a: scala.Int, b: scala.Int): scala.Int = {
    val quot = a / b
    if ((a ^ b) >= 0 || quot * b == a) quot
    else quot - 1
  }

  @inline
  def floorDiv(a: scala.Long, b: scala.Int): scala.Long =
    floorDiv(a, b.toLong)

  @inline
  def floorDiv(a: scala.Long, b: scala.Long): scala.Long = {
    val quot = a / b
    if ((a ^ b) >= 0L || quot * b == a) quot
    else quot - 1L
  }

  @inline
  def floorMod(a: scala.Int, b: scala.Int): scala.Int = {
    val rem = a % b
    if ((a ^ b) >= 0 || rem == 0) rem
    else rem + b
  }

  @inline
  def floorMod(a: scala.Long, b: scala.Int): scala.Int =
    floorMod(a, b.toLong).toInt

  @inline
  def floorMod(a: scala.Long, b: scala.Long): scala.Long = {
    val rem = a % b
    if ((a ^ b) >= 0L || rem == 0L) rem
    else rem + b
  }
}
