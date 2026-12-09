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

package org.scalajs.testsuite.javalib.lang

import org.junit.Test
import org.junit.Assert._
import org.junit.Assume._

import java.lang.{Double => JDouble, Float => JFloat}
import java.lang.Math

// Imported under different names for historical reasons
import org.scalajs.testsuite.utils.AssertExtensions.{assertExactEquals => assertSameDouble}
import org.scalajs.testsuite.utils.AssertExtensions.{assertExactEquals => assertSameFloat}

import org.scalajs.testsuite.utils.AssertThrows.assertThrows
import org.scalajs.testsuite.utils.Platform._

import scala.scalajs.LinkingInfo.{linkTimeIf, moduleKind}
import scala.scalajs.LinkingInfo.ModuleKind.WasmModule

class MathTest {

  @noinline
  private def hideFromOptimizer(x: Int): Int = x

  @Test def absInt(): Unit = {
    assertEquals(0, Math.abs(0))
    assertEquals(156, Math.abs(156))
    assertEquals(156, Math.abs(-156))
    assertEquals(49841354, Math.abs(49841354))
    assertEquals(98433, Math.abs(-98433))
    assertEquals(Int.MaxValue, Math.abs(Int.MaxValue))
    assertEquals(Int.MaxValue, Math.abs(Int.MinValue + 1))
    assertEquals(Int.MinValue, Math.abs(Int.MinValue))
  }

  @Test def absLong(): Unit = {
    assertEquals(0L, Math.abs(0L))
    assertEquals(156L, Math.abs(156L))
    assertEquals(156L, Math.abs(-156L))
    assertEquals(498413546584635135L, Math.abs(498413546584635135L))
    assertEquals(984335433487676L, Math.abs(-984335433487676L))
    assertEquals(Long.MaxValue, Math.abs(Long.MaxValue))
    assertEquals(Long.MaxValue, Math.abs(Long.MinValue + 1L))
    assertEquals(Long.MinValue, Math.abs(Long.MinValue))
  }

  @Test def absFloat(): Unit = {
    @noinline def testNoinline(expected: Float, arg: Float): Unit =
      assertSameFloat(expected, Math.abs(arg))

    @inline def test(expected: Float, arg: Float): Unit = {
      testNoinline(expected, arg)
      assertSameFloat(expected, Math.abs(arg))
    }

    test(0.0f, 0.0f)
    test(0.0f, -0.0f)
    test(42.156f, 42.156f)
    test(42.654f, -42.654f)
    test(Float.PositiveInfinity, Float.PositiveInfinity)
    test(Float.PositiveInfinity, Float.NegativeInfinity)
    test(Float.NaN, Float.NaN)
  }

  @Test def absDouble(): Unit = {
    @noinline def testNoinline(expected: Double, arg: Double): Unit =
      assertSameDouble(expected, Math.abs(arg))

    @inline def test(expected: Double, arg: Double): Unit = {
      testNoinline(expected, arg)
      assertSameDouble(expected, Math.abs(arg))
    }

    test(0.0, 0.0)
    test(0.0, -0.0)
    test(42.156, 42.156)
    test(42.654, -42.654)
    test(Double.PositiveInfinity, Double.PositiveInfinity)
    test(Double.PositiveInfinity, Double.NegativeInfinity)
    test(Double.NaN, Double.NaN)
  }

  @Test def maxInt(): Unit = {
    assertEquals(0, Math.max(0, 0))
    assertEquals(2, Math.max(0, 2))
    assertEquals(2, Math.max(2, 0))
  }

  @Test def maxLong(): Unit = {
    assertEquals(Long.MaxValue, Math.max(Long.MaxValue, 0))
    assertEquals(0L, Math.max(Long.MinValue, 0))
  }

  @Test def maxFloat(): Unit = {
    @noinline def testNoinline(expected: Float, x: Float, y: Float): Unit =
      assertSameFloat(expected, Math.max(x, y))

    @inline def test(expected: Float, x: Float, y: Float): Unit = {
      testNoinline(expected, x, y)
      assertSameFloat(expected, Math.max(x, y))
    }

    test(2.0f, 0.0f, 2.0f)
    test(0.0f, -2.5f, 0.0f)
    test(-0.0f, -2.5f, -0.0f)
    test(-0.0f, -0.0f, -2.5f)

    test(0.0f, 0.0f, 0.0f)
    test(0.0f, -0.0f, 0.0f)
    test(0.0f, 0.0f, -0.0f)
    test(-0.0f, -0.0f, -0.0f)

    test(Float.PositiveInfinity, Float.PositiveInfinity, 0.0f)
    test(0.0f, Float.NegativeInfinity, 0.0f)

    test(Float.NaN, Float.NaN, 0.0f)
    test(Float.NaN, 0.0f, Float.NaN)
    test(Float.NaN, Float.NaN, Float.PositiveInfinity)
    test(Float.NaN, Float.NegativeInfinity, Float.NaN)
    test(Float.NaN, Float.NaN, Float.NaN)
  }

  @Test def maxDouble(): Unit = {
    @noinline def testNoinline(expected: Double, x: Double, y: Double): Unit =
      assertSameDouble(expected, Math.max(x, y))

    @inline def test(expected: Double, x: Double, y: Double): Unit = {
      testNoinline(expected, x, y)
      assertSameDouble(expected, Math.max(x, y))
    }

    test(2.0, 0.0, 2.0)
    test(0.0, -2.5, 0.0)
    test(-0.0, -2.5, -0.0)
    test(-0.0, -0.0, -2.5)

    test(0.0, 0.0, 0.0)
    test(0.0, -0.0, 0.0)
    test(0.0, 0.0, -0.0)
    test(-0.0, -0.0, -0.0)

    test(Double.PositiveInfinity, Double.PositiveInfinity, 0.0)
    test(0.0, Double.NegativeInfinity, 0.0)

    test(Double.NaN, Double.NaN, 0.0)
    test(Double.NaN, 0.0, Double.NaN)
    test(Double.NaN, Double.NaN, Double.PositiveInfinity)
    test(Double.NaN, Double.NegativeInfinity, Double.NaN)
    test(Double.NaN, Double.NaN, Double.NaN)
  }

  @Test def minInt(): Unit = {
    assertEquals(0, Math.min(0, 0))
    assertEquals(-5, Math.min(0, -5))
    assertEquals(0, Math.min(2, 0))
  }

  @Test def minLong(): Unit = {
    assertEquals(0L, Math.min(Long.MaxValue, 0))
    assertEquals(Long.MinValue, Math.min(Long.MinValue, 0))
  }

  @Test def minFloat(): Unit = {
    @noinline def testNoinline(expected: Float, x: Float, y: Float): Unit =
      assertSameFloat(expected, Math.min(x, y))

    @inline def test(expected: Float, x: Float, y: Float): Unit = {
      testNoinline(expected, x, y)
      assertSameFloat(expected, Math.min(x, y))
    }

    test(0.0f, 0.0f, 2.0f)
    test(-0.0f, -0.0f, 2.0f)
    test(-2.5f, -2.5f, 0.0f)
    test(-2.5f, 0.0f, -2.5f)

    test(0.0f, 0.0f, 0.0f)
    test(-0.0f, -0.0f, 0.0f)
    test(-0.0f, 0.0f, -0.0f)
    test(-0.0f, -0.0f, -0.0f)

    test(0.0f, Float.PositiveInfinity, 0.0f)
    test(Float.NegativeInfinity, Float.NegativeInfinity, 0.0f)

    test(Float.NaN, Float.NaN, 0.0f)
    test(Float.NaN, 0.0f, Float.NaN)
    test(Float.NaN, Float.NaN, Float.PositiveInfinity)
    test(Float.NaN, Float.NegativeInfinity, Float.NaN)
    test(Float.NaN, Float.NaN, Float.NaN)
  }

  @Test def minDouble(): Unit = {
    @noinline def testNoinline(expected: Double, x: Double, y: Double): Unit =
      assertSameDouble(expected, Math.min(x, y))

    @inline def test(expected: Double, x: Double, y: Double): Unit = {
      testNoinline(expected, x, y)
      assertSameDouble(expected, Math.min(x, y))
    }

    test(0.0, 0.0, 2.0)
    test(-0.0, -0.0, 2.0)
    test(-2.5, -2.5, 0.0)
    test(-2.5, 0.0, -2.5)

    test(0.0, 0.0, 0.0)
    test(-0.0, -0.0, 0.0)
    test(-0.0, 0.0, -0.0)
    test(-0.0, -0.0, -0.0)

    test(0.0, Double.PositiveInfinity, 0.0)
    test(Double.NegativeInfinity, Double.NegativeInfinity, 0.0)

    test(Double.NaN, Double.NaN, 0.0)
    test(Double.NaN, 0.0, Double.NaN)
    test(Double.NaN, Double.NaN, Double.PositiveInfinity)
    test(Double.NaN, Double.NegativeInfinity, Double.NaN)
    test(Double.NaN, Double.NaN, Double.NaN)
  }

  @Test def floor(): Unit = {
    @noinline def fromBits(bits: Long): Double = JDouble.longBitsToDouble(bits)

    @noinline def testNoinline(expected: Double, arg: Double): Unit =
      assertSameDouble(expected, Math.floor(arg))

    @inline def test(expected: Double, arg: Double): Unit = {
      testNoinline(expected, arg)
      assertSameDouble(expected, Math.floor(arg))
    }

    // Specials
    test(0.0, 0.0)
    test(-0.0, -0.0)
    test(Double.PositiveInfinity, Double.PositiveInfinity)
    test(Double.NegativeInfinity, Double.NegativeInfinity)
    test(Double.NaN, Double.NaN)

    // Basic cases
    test(5.0, 5.0)
    test(5.0, 5.7)
    test(-6.0, -5.7)
    test(0.0, 0.5)
    test(-1.0, -0.5)

    // Exponent = 19, 2^19 = 524288
    test(524288.0, fromBits(0x4120000000000000L))
    test(524288.0, fromBits(0x4120000000000001L))
    test(-524289.0, fromBits(0xc120000000000001L))

    // Exponent = 20, 2^20 = 1048576
    test(1048576.0, fromBits(0x4130000000000000L))
    test(1048576.0, fromBits(0x4130000000000001L))
    test(-1048577.0, fromBits(0xc130000000000001L))

    // Exponent = 51, 2^51 = 2251799813685248
    test(2251799813685248.0, fromBits(0x4320000000000000L))
    test(2251799813685248.0, fromBits(0x4320000000000001L))
    test(-2251799813685249.0, fromBits(0xc320000000000001L))

    // Exponent = 52. All values are exact integers beyond this point.
    test(4503599627370496.0, fromBits(0x4330000000000000L))
    test(4503599627370497.0, fromBits(0x4330000000000001L))
    test(-4503599627370496.0, fromBits(0xc330000000000000L))
    test(-4503599627370497.0, fromBits(0xc330000000000001L))
  }

  @Test def floorForFloat(): Unit = {
    // Math.floor(float.toDouble).toFloat is subject to an optimization

    @inline def floatFloor(x: Float): Float = Math.floor(x.toDouble).toFloat

    @noinline def fromBits(bits: Int): Float = JFloat.intBitsToFloat(bits)

    @noinline def testNoinline(expected: Float, arg: Float): Unit =
      assertSameFloat(expected, floatFloor(arg))

    @inline def test(expected: Float, arg: Float): Unit = {
      testNoinline(expected, arg)
      assertSameFloat(expected, floatFloor(arg))
    }

    // Specials
    test(0.0f, 0.0f)
    test(-0.0f, -0.0f)
    test(Float.PositiveInfinity, Float.PositiveInfinity)
    test(Float.NegativeInfinity, Float.NegativeInfinity)
    test(Float.NaN, Float.NaN)

    // Basic cases
    test(5.0f, 5.0f)
    test(5.0f, 5.7f)
    test(-6.0f, -5.7f)
    test(0.0f, 0.5f)
    test(-1.0f, -0.5f)

    // Exponent = 15, 2^15 = 32768
    test(32767.0f, fromBits(0x46ffffff))
    test(32768.0f, fromBits(0x47000000))
    test(32768.0f, fromBits(0x47000001))
    test(-32769.0f, fromBits(0xc7000001))

    // Exponent = 16, 2^16 = 65536
    test(65535.0f, fromBits(0x477fffff))
    test(65536.0f, fromBits(0x47800000))
    test(65536.0f, fromBits(0x47800001))
    test(-65537.0f, fromBits(0xc7800001))

    // Exponent = 22, 2^22 = 4194304
    test(4194303.0f, fromBits(0x4a7fffff))
    test(4194304.0f, fromBits(0x4a800000))
    test(4194304.0f, fromBits(0x4a800001))
    test(-4194305.0f, fromBits(0xca800001))

    // Exponent = 23. All values are exact integers beyond this point.
    test(8388608.0f, fromBits(0x4b000000))
    test(8388609.0f, fromBits(0x4b000001))
    test(-8388608.0f, fromBits(0xcb000000))
    test(-8388609.0f, fromBits(0xcb000001))
  }

  @Test def ceil(): Unit = {
    @noinline def fromBits(bits: Long): Double = JDouble.longBitsToDouble(bits)

    @noinline def testNoinline(expected: Double, arg: Double): Unit =
      assertSameDouble(expected, Math.ceil(arg))

    @inline def test(expected: Double, arg: Double): Unit = {
      testNoinline(expected, arg)
      assertSameDouble(expected, Math.ceil(arg))
    }

    // Specials
    test(0.0, 0.0)
    test(-0.0, -0.0)
    test(Double.PositiveInfinity, Double.PositiveInfinity)
    test(Double.NegativeInfinity, Double.NegativeInfinity)
    test(Double.NaN, Double.NaN)

    // Basic cases
    test(5.0, 5.0)
    test(6.0, 5.7)
    test(-5.0, -5.7)
    test(1.0, 0.5)
    test(-0.0, -0.5)

    // Exponent = 19, 2^19 = 524288
    test(524288.0, fromBits(0x4120000000000000L))
    test(524289.0, fromBits(0x4120000000000001L))
    test(-524288.0, fromBits(0xc120000000000001L))

    // Exponent = 20, 2^20 = 1048576
    test(1048576.0, fromBits(0x4130000000000000L))
    test(1048577.0, fromBits(0x4130000000000001L))
    test(-1048576.0, fromBits(0xc130000000000001L))

    // Exponent = 51, 2^51 = 2251799813685248
    test(2251799813685248.0, fromBits(0x4320000000000000L))
    test(2251799813685249.0, fromBits(0x4320000000000001L))
    test(-2251799813685248.0, fromBits(0xc320000000000001L))

    // Exponent = 52. All values are exact integers beyond this point.
    test(4503599627370496.0, fromBits(0x4330000000000000L))
    test(4503599627370497.0, fromBits(0x4330000000000001L))
    test(-4503599627370496.0, fromBits(0xc330000000000000L))
    test(-4503599627370497.0, fromBits(0xc330000000000001L))
  }

  @Test def ceilForFloat(): Unit = {
    // Math.ceil(float.toDouble).toFloat is subject to an optimization

    @inline def floatCeil(x: Float): Float = Math.ceil(x.toDouble).toFloat

    @noinline def fromBits(bits: Int): Float = JFloat.intBitsToFloat(bits)

    @noinline def testNoinline(expected: Float, arg: Float): Unit =
      assertSameFloat(expected, floatCeil(arg))

    @inline def test(expected: Float, arg: Float): Unit = {
      testNoinline(expected, arg)
      assertSameFloat(expected, floatCeil(arg))
    }

    // Specials
    test(0.0f, 0.0f)
    test(-0.0f, -0.0f)
    test(Float.PositiveInfinity, Float.PositiveInfinity)
    test(Float.NegativeInfinity, Float.NegativeInfinity)
    test(Float.NaN, Float.NaN)

    // Basic cases
    test(5.0f, 5.0f)
    test(6.0f, 5.7f)
    test(-5.0f, -5.7f)
    test(1.0f, 0.5f)
    test(-0.0f, -0.5f)

    // Exponent = 15, 2^15 = 32768
    test(32768.0f, fromBits(0x46ffffff))
    test(32768.0f, fromBits(0x47000000))
    test(32769.0f, fromBits(0x47000001))
    test(-32768.0f, fromBits(0xc7000001))

    // Exponent = 16, 2^16 = 65536
    test(65536.0f, fromBits(0x477fffff))
    test(65536.0f, fromBits(0x47800000))
    test(65537.0f, fromBits(0x47800001))
    test(-65536.0f, fromBits(0xc7800001))

    // Exponent = 22, 2^22 = 4194304
    test(4194304.0f, fromBits(0x4a7fffff))
    test(4194304.0f, fromBits(0x4a800000))
    test(4194305.0f, fromBits(0x4a800001))
    test(-4194304.0f, fromBits(0xca800001))

    // Exponent = 23. All values are exact integers beyond this point.
    test(8388608.0f, fromBits(0x4b000000))
    test(8388609.0f, fromBits(0x4b000001))
    test(-8388608.0f, fromBits(0xcb000000))
    test(-8388609.0f, fromBits(0xcb000001))
  }

  @Test def sqrt(): Unit = {
    @noinline def testNoinline(expected: Double, arg: Double): Unit =
      assertSameDouble(expected, Math.sqrt(arg))

    @inline def test(expected: Double, arg: Double): Unit = {
      testNoinline(expected, arg)
      assertSameDouble(expected, Math.sqrt(arg))
    }

    // Specials
    test(0.0, 0.0)
    test(-0.0, -0.0)
    test(Double.PositiveInfinity, Double.PositiveInfinity)
    test(Double.NaN, Double.NegativeInfinity)
    test(Double.NaN, Double.NaN)

    // Basic cases
    test(9.56959713346483e153, 9.157718929681829e307)
    test(8.525008494207994e153, 7.267576982631846e307)
    test(5.68905116077134e153, 3.2365303109873735e307)
    test(1.0653008761342563e154, 1.134865956692414e308)
    test(6.688655530537585e153, 4.4738112806191015e307)
    test(1.1439113581320376e154, 1.3085331952634828e308)
    test(4.609661560930272e153, 2.1248979706318112e307)
    test(5.555519057098493e153, 3.086379199378452e307)
    test(3.1183312917412086e153, 9.723990045052396e306)
    test(3.0131347125745516e153, 9.078980796121726e306)
    test(1.3315558111759214e154, 1.773040878276366e308)
    test(7.7810712907502e153, 6.054507043173698e307)
    test(1.1412957080195078e154, 1.3025558931437497e308)
    test(1.0028524230206328e154, 1.0057129823583541e308)
    test(4.201815300993636e153, 1.7655251823664245e307)

    // Negatives
    test(Double.NaN, -Double.MinPositiveValue)
    test(Double.NaN, Double.MinValue)
    test(Double.NaN, -5.0)
  }

  @Test def sqrtForFloat(): Unit = {
    // Math.sqrt(float.toDouble).toFloat is subject to an optimization

    @inline def floatSqrt(x: Float): Float = Math.sqrt(x.toDouble).toFloat

    @noinline def testNoinline(expected: Float, arg: Float): Unit =
      assertSameFloat(expected, floatSqrt(arg))

    @inline def test(expected: Float, arg: Float): Unit = {
      testNoinline(expected, arg)
      assertSameFloat(expected, floatSqrt(arg))
    }

    // Specials
    test(0.0f, 0.0f)
    test(-0.0f, -0.0f)
    test(Float.PositiveInfinity, Float.PositiveInfinity)
    test(Float.NaN, Float.NegativeInfinity)
    test(Float.NaN, Float.NaN)

    // Basic cases
    test(1.467785e-6f, 2.1543928e-12f)
    test(3.718628e-15f, 1.3828194e-29f)
    test(4.1577532e-13f, 1.7286913e-25f)
    test(474892.8f, 2.25523171e11f)
    test(5.1487678e-8f, 2.650981e-15f)
    test(7.4896282e8f, 5.60945338e17f)
    test(4.1672856e-11f, 1.736627e-21f)
    test(1.092528e-4f, 1.1936173e-8f)
    test(5.1608409e16f, 2.6634277e33f)
    test(1.97523517e10f, 3.9015542e20f)
    test(1.21929882e9f, 1.48668953e18f)
    test(1.221521e-14f, 1.4921137e-28f)
    test(3.1667793e-10f, 1.0028491e-19f)
    test(2.3522372f, 5.53302f)
    test(5.047151f, 25.473732f)

    // Negatives
    test(Float.NaN, -Float.MinPositiveValue)
    test(Float.NaN, Float.MinValue)
    test(Float.NaN, -5.0f)
  }

  @Test def fmaDouble(): Unit = {
    import Double.{
      MinPositiveValue => MinPos,
      PositiveInfinity => PosInf,
      NegativeInfinity => NegInf,
      NaN
    }
    import JDouble.{MIN_NORMAL => MinNormal}
    import Math.fma

    val MaxSubnormal = 2.225073858507201e-308 // nextDown(MinNormal)

    def hf(s: String): Double = java.lang.Double.parseDouble(s)

    // Specials

    for (x <- List(+0.0, -0.0, NaN, PosInf, NegInf, 56.5, -103.25)) {
      // JavaDoc: > If any argument is NaN, the result is NaN.
      for (y <- List(+0.0, -0.0, NaN, PosInf, NegInf, 56.5, -103.25)) {
        assertSameDouble(s"$x, $y", NaN, fma(NaN, x, y))
        assertSameDouble(s"$x, $y", NaN, fma(x, NaN, y))
        assertSameDouble(s"$x, $y", NaN, fma(x, y, NaN))
      }

      // > If one of the first two arguments is infinite and the other is zero, the result is NaN.
      assertSameDouble(s"$x", NaN, fma(PosInf, +0.0, x))
      assertSameDouble(s"$x", NaN, fma(PosInf, -0.0, x))
      assertSameDouble(s"$x", NaN, fma(NegInf, +0.0, x))
      assertSameDouble(s"$x", NaN, fma(NegInf, -0.0, x))
      assertSameDouble(s"$x", NaN, fma(+0.0, PosInf, x))
      assertSameDouble(s"$x", NaN, fma(-0.0, PosInf, x))
      assertSameDouble(s"$x", NaN, fma(+0.0, NegInf, x))
      assertSameDouble(s"$x", NaN, fma(-0.0, NegInf, x))

      /* > If the exact product of the first two arguments is infinite
       * > (in other words, at least one of the arguments is infinite and the
       * > other is neither zero nor NaN) and the third argument is an infinity
       * > of the opposite sign, the result is NaN.
       */
      if (x != 0.0 && !x.isNaN) {
        val infSameSignAsX = Math.copySign(PosInf, x)

        assertSameDouble(s"$x", NaN, fma(PosInf, x, -infSameSignAsX))
        assertSameDouble(s"$x", NaN, fma(NegInf, x, infSameSignAsX))
        assertSameDouble(s"$x", NaN, fma(x, PosInf, -infSameSignAsX))
        assertSameDouble(s"$x", NaN, fma(x, NegInf, infSameSignAsX))

        assertSameDouble(s"$x", infSameSignAsX, fma(PosInf, x, infSameSignAsX))
        assertSameDouble(s"$x", -infSameSignAsX, fma(NegInf, x, -infSameSignAsX))
        assertSameDouble(s"$x", infSameSignAsX, fma(x, PosInf, infSameSignAsX))
        assertSameDouble(s"$x", -infSameSignAsX, fma(x, NegInf, -infSameSignAsX))
      }
    }

    // Zero results because of multiplication by 0

    assertSameDouble(+0.0, fma(+0.0, +5.0, +0.0))
    assertSameDouble(+0.0, fma(+0.0, -5.0, +0.0))
    assertSameDouble(+0.0, fma(+5.0, +0.0, +0.0))
    assertSameDouble(+0.0, fma(-5.0, +0.0, +0.0))
    assertSameDouble(+0.0, fma(+0.0, +5.0, -0.0))
    assertSameDouble(-0.0, fma(+0.0, -5.0, -0.0))
    assertSameDouble(+0.0, fma(+5.0, +0.0, -0.0))
    assertSameDouble(-0.0, fma(-5.0, +0.0, -0.0))

    // Complete underflow with a zero addition

    assertSameDouble(+0.0, fma(MinPos, MinPos, +0.0))
    assertSameDouble(-0.0, fma(MinPos, -MinPos, +0.0))
    assertSameDouble(-0.0, fma(-MinPos, MinPos, +0.0))
    assertSameDouble(+0.0, fma(-MinPos, -MinPos, +0.0))
    assertSameDouble(+0.0, fma(MinPos, MinPos, -0.0))
    assertSameDouble(-0.0, fma(MinPos, -MinPos, -0.0))
    assertSameDouble(-0.0, fma(-MinPos, MinPos, -0.0))
    assertSameDouble(+0.0, fma(-MinPos, -MinPos, -0.0))

    // Complete underflow with non-zero inputs

    assertSameDouble(
        +0.0, fma(1.7377773466863206e-151, 3.648896890638589e-159, -6.3409703569459e-310))
    assertSameDouble(
        -0.0, fma(1.3319436144879681e-151, 1.5621976803919535e-159, -2.080759224966e-310))
    assertSameDouble(+0.0, fma(1.9687885562358497e-151, 1.600686569901269e-160, -3.151413400942e-311))
    assertSameDouble(
        -0.0, fma(1.7377773466863206e-151, -3.648896890638589e-159, 6.3409703569459e-310))
    assertSameDouble(
        +0.0, fma(-1.3319436144879681e-151, 1.5621976803919535e-159, 2.080759224966e-310))
    assertSameDouble(-0.0, fma(1.9687885562358497e-151, -1.600686569901269e-160, 3.151413400942e-311))

    // Gradual underflow

    assertSameDouble(
        1.11e-321, fma(4.4300641735474265e-152, 2.6157650869134378e-154, -1.158800719795139e-305))
    assertSameDouble(
        3.16e-322, fma(1.7689659899810932e-152, 2.404368878255236e-154, -4.253246773002504e-306))
    assertSameDouble(
        -1.11e-321, fma(4.4300641735474265e-152, -2.6157650869134378e-154, 1.158800719795139e-305))
    assertSameDouble(
        -3.16e-322, fma(-1.7689659899810932e-152, 2.404368878255236e-154, 4.253246773002504e-306))

    // Limit between rounding down to zero or up to MinPos

    assertSameDouble(+0.0, fma(MinPos, 1.4541328136802254, -MinPos))
    assertSameDouble(+MinPos, fma(1.5458671863197746, MinPos, -MinPos))
    assertSameDouble(+0.0, fma(1.5, MinPos, -MinPos)) // tie break to even
    assertSameDouble(-0.0, fma(1.5, MinPos, -MinPos * 2.0)) // tie break to even
    assertSameDouble(-0.0, fma(1.5458671863197746, MinPos, -MinPos * 2.0))
    assertSameDouble(-MinPos, fma(MinPos, 1.4541328136802254, -MinPos * 2.0))

    assertSameDouble(-0.0, fma(-MinPos, 1.4541328136802254, MinPos))
    assertSameDouble(-MinPos, fma(1.5458671863197746, -MinPos, MinPos))
    assertSameDouble(-0.0, fma(-1.5, MinPos, MinPos)) // tie break to even
    assertSameDouble(+0.0, fma(1.5, -MinPos, MinPos * 2.0)) // tie break to even
    assertSameDouble(+0.0, fma(-1.5458671863197746, MinPos, MinPos * 2.0))
    assertSameDouble(+MinPos, fma(MinPos, -1.4541328136802254, MinPos * 2.0))

    // Limit between rounding down to largest-subnormal or up to smallest-normal

    assertSameDouble(MinNormal, fma(MinPos, -0.49999999999999994, MinNormal))
    assertSameDouble(MinNormal, fma(MinPos, -0.5, MinNormal)) // tie break to even
    assertSameDouble(MaxSubnormal, fma(MinPos, -0.5000000000000001, MinNormal))
    assertSameDouble(-MinNormal, fma(MinPos, 0.49999999999999994, -MinNormal))
    assertSameDouble(-MinNormal, fma(MinPos, 0.5, -MinNormal)) // tie break to even
    assertSameDouble(-MaxSubnormal, fma(MinPos, 0.5000000000000001, -MinNormal))

    // Product overflows, but addition saves it or almost saves it

    assertSameDouble(Double.MaxValue, fma(8.98846567431158e307, 2.0, -9.979201547673601e291))
    assertSameDouble(PosInf, fma(8.98846567431158e307, 2.0, -9.9792015476736e291))
    assertSameDouble(PosInf, fma(8.98846567431158e307, 2.0, -9.979201547673598e291))
    assertSameDouble(PosInf, fma(8.98846567431158e307, 2.0, -Double.MinPositiveValue))
    assertSameDouble(-Double.MaxValue, fma(8.98846567431158e307, -2.0, 9.979201547673601e291))
    assertSameDouble(NegInf, fma(8.98846567431158e307, -2.0, 9.9792015476736e291))
    assertSameDouble(NegInf, fma(8.98846567431158e307, -2.0, 9.979201547673598e291))

    // Other cases of overflow close to the boundary

    assertSameDouble(PosInf, fma(8.98846567431158e307, 2.0, -0.0))
    assertSameDouble(PosInf, fma(8.98846567431158e307, 2.0, +9.979201547673598e291))
    assertSameDouble(PosInf, fma(Double.MaxValue, 2.0, +0.1))
    assertSameDouble(PosInf, fma(Double.MaxValue, 2.0, -0.1))
    assertSameDouble(Double.MaxValue, fma(Double.MaxValue, 2.0, -Double.MaxValue))
    assertSameDouble(PosInf, fma(Double.MaxValue, 2.0, +Double.MaxValue))

    /* Test cases ported from Go's test suite, under a BSD-style license.
     * https://github.com/golang/go/blob/eb0f49bc956748d26120444f14adfc6fad77e18e/src/math/all_test.go#L2096-L2164
     * License: https://github.com/golang/go/blob/eb0f49bc956748d26120444f14adfc6fad77e18e/LICENSE
     */

    def test(x: Double, y: Double, z: Double, expected: Double): Unit =
      assertSameDouble(expected, fma(x, y, z))

    // Large exponent spread
    test(-3.999999999999087, -1.1123914289620494e-16, -7.999877929687506, -7.999877929687505)
    test(3.999999999999087, 1.1123914289620494e-16, 7.999877929687506, 7.999877929687507)
    test(-262112.0000004768, -0.06251525855623184, 1.1102230248837136e-16, 16385.99945072085)
    test(-6.462348523533467e-27, -2.3763644720331857e-211, 4.000000000931324, 4.000000000931324)

    // Effective addition
    test(-2.0000000037252907, 6.7904383376e-313, -3.3951933161e-313, -1.697607001654e-312)
    test(-0.12499999999999999, 512.007568359375, -1.4193627164960366e-16, -64.00094604492188)
    test(-2.7550648847397148e-39, -3.4028301595800694e+38, 0.9960937495343386, 1.9335955376735676)
    test(5.723369164769208e+24, 3.8149300927159385e-06, 1.84489958778182e+19, 4.028324913621874e+19)
    test(-0.4843749999990904, -3.6893487872543293e+19, 9.223653786709391e+18, 2.7093936974938993e+19)
    test(-3.8146972665201165e-06, 4.2949672959999385e+09, -2.2204460489938386e-16,
        -16384.000003844263)
    test(6.98156394130982e-309, -1.1072962560000002e+09, -4.4414561548793455e-308,
        -7.73065965765153e-300)

    // Effective subtraction
    test(5e-324, 4.5, -2e-323, 0)
    test(5e-324, 7, -3.5e-323, 0)
    test(5e-324, 0.5000000000000001, -5e-324, -0.0)
    test(-2.1240680525e-314, -1.233647078189316e+308, -0.25781249999954525, -0.25780987964919844)
    test(8.579992955364441e-308, 0.6037391876780558, -4.4501307410480706e-308, 7.29947236107098e-309)
    test(
        -4.450143471986689e-308, -0.9960937499927239, -4.450419332475649e-308, -1.7659233458788e-310)
    test(
        1.4932076393918112, -2.2248022430460833e-308, 4.449875571054211e-308, 1.127783865601762e-308)

    // Overflow
    test(-2.288020632214759e+38, -8.98846570988901e+307, 1.7696041796300924e+308, PosInf)
    test(1.4888652783208255e+308, -9.007199254742012e+15, -6.807282911929205e+38, NegInf)
    test(9.142703268902826e+192, -1.3504889569802838e+296, -1.9082200803806996e-89, NegInf)

    // Finite x and y, but non-finite z.
    test(31.99218749627471, -1.7976930544991702e+308, PosInf, PosInf)
    test(-1.7976931281784667e+308, -2.0009765625002265, NegInf, NegInf)

    // Special
    test(0, 0, 0, 0)
    test(-0.0, 0, 0, 0)
    test(0, 0, -0.0, 0)
    test(-0.0, 0, -0.0, -0.0)
    test(-1.1754226043408471e-38, NaN, PosInf, NaN)
    test(0, 0, 2.22507385643494e-308, 2.22507385643494e-308)
    test(-8.65697792e+09, NaN, -7.516192799999999e+09, NaN)
    test(-0.00012207403779029757, 3.221225471996093e+09, NaN, NaN)
    test(NegInf, 0.1252441407414153, -1.387184532981584e-76, NegInf)
    test(PosInf, 1.525878907671432e-05, -9.214364835452549e+18, PosInf)

    // Random
    test(0.1777916152213626, -32.000015266239636, -2.2204459148334633e-16, -5.689334401293007)
    test(-2.0816681711722314e-16, -0.4997558592585846, -0.9465627129124969, -0.9465627129124968)
    test(-1.9999997615814211, 1.8518819259933516e+19, 16.874999999999996, -3.703763410463646e+19)
    test(-0.12499994039717421, 32767.99999976135, -2.0752587082923246e+19, -2.075258708292325e+19)
    test(7.705600568510257e-34, -1.801432979000528e+16, -0.17224197722973714, -0.17224197722973716)
    test(3.8988133103758913e-308, -0.9848632812499999, 3.893879244098556e-308, 5.40811742605814e-310)
    test(-0.012651981190687427, 6.911985574912436e+38, 6.669240527007144e+18, -8.745031148409496e+36)
    test(
        4.612811918325842e+18, 1.4901161193847641e-08, 2.6077032311277997e-08, 6.873625395187494e+10)
    test(-9.094947033611148e-13, 4.450691014249257e-308, 2.086006742350485e-308,
        2.086006742346437e-308)
    test(-7.751454006381804e-05, 5.588653777189071e-308, -2.2207280111272877e-308,
        -2.2211612130544025e-308)

    // Issue https://github.com/golang/go/issues/61130 (exact cancellation)
    test(-1.0, 1.0, 1.0, 0.0)
    test(1.0, 1.0, -1.0, 0.0)

    // Issue https://github.com/golang/go/issues/73757
    test(MinNormal, -MinNormal, 0.0, -0.0)
    test(-0.0, 1.0, 0.0, 0.0)
    test(1.0, -0.0, 0.0, 0.0)
  }

  @Test def fmaFloat(): Unit = {
    import Float.{
      MinPositiveValue => MinPos,
      PositiveInfinity => PosInf,
      NegativeInfinity => NegInf,
      NaN
    }
    import Math.fma

    import java.lang.Float.{intBitsToFloat => fromBits}

    // Specials

    for (x <- List(+0.0f, -0.0f, NaN, PosInf, NegInf, 56.5f, -103.25f)) {
      // JavaDoc: > If any argument is NaN, the result is NaN.
      for (y <- List(+0.0f, -0.0f, NaN, PosInf, NegInf, 56.5f, -103.25f)) {
        assertSameFloat(s"$x, $y", NaN, fma(NaN, x, y))
        assertSameFloat(s"$x, $y", NaN, fma(x, NaN, y))
        assertSameFloat(s"$x, $y", NaN, fma(x, y, NaN))
      }

      // > If one of the first two arguments is infinite and the other is zero, the result is NaN.
      assertSameFloat(s"$x", NaN, fma(PosInf, +0.0f, x))
      assertSameFloat(s"$x", NaN, fma(PosInf, -0.0f, x))
      assertSameFloat(s"$x", NaN, fma(NegInf, +0.0f, x))
      assertSameFloat(s"$x", NaN, fma(NegInf, -0.0f, x))
      assertSameFloat(s"$x", NaN, fma(+0.0f, PosInf, x))
      assertSameFloat(s"$x", NaN, fma(-0.0f, PosInf, x))
      assertSameFloat(s"$x", NaN, fma(+0.0f, NegInf, x))
      assertSameFloat(s"$x", NaN, fma(-0.0f, NegInf, x))

      /* > If the exact product of the first two arguments is infinite
       * > (in other words, at least one of the arguments is infinite and the
       * > other is neither zero nor NaN) and the third argument is an infinity
       * > of the opposite sign, the result is NaN.
       */
      if (x != 0.0f && !x.isNaN) {
        val infSameSignAsX = Math.copySign(PosInf, x)

        assertSameFloat(s"$x", NaN, fma(PosInf, x, -infSameSignAsX))
        assertSameFloat(s"$x", NaN, fma(NegInf, x, infSameSignAsX))
        assertSameFloat(s"$x", NaN, fma(x, PosInf, -infSameSignAsX))
        assertSameFloat(s"$x", NaN, fma(x, NegInf, infSameSignAsX))

        assertSameFloat(s"$x", infSameSignAsX, fma(PosInf, x, infSameSignAsX))
        assertSameFloat(s"$x", -infSameSignAsX, fma(NegInf, x, -infSameSignAsX))
        assertSameFloat(s"$x", infSameSignAsX, fma(x, PosInf, infSameSignAsX))
        assertSameFloat(s"$x", -infSameSignAsX, fma(x, NegInf, -infSameSignAsX))
      }
    }

    // Zero results

    assertSameFloat(+0.0f, fma(MinPos, MinPos, +0.0f))
    assertSameFloat(-0.0f, fma(MinPos, -MinPos, +0.0f))
    assertSameFloat(-0.0f, fma(-MinPos, MinPos, +0.0f))
    assertSameFloat(+0.0f, fma(-MinPos, -MinPos, +0.0f))
    assertSameFloat(+0.0f, fma(MinPos, MinPos, -0.0f))
    assertSameFloat(-0.0f, fma(MinPos, -MinPos, -0.0f))
    assertSameFloat(-0.0f, fma(-MinPos, MinPos, -0.0f))
    assertSameFloat(+0.0f, fma(-MinPos, -MinPos, -0.0f))
    assertSameFloat(+0.0f, fma(+0.0f, +5.0f, +0.0f))
    assertSameFloat(+0.0f, fma(+0.0f, -5.0f, +0.0f))
    assertSameFloat(+0.0f, fma(+5.0f, +0.0f, +0.0f))
    assertSameFloat(+0.0f, fma(-5.0f, +0.0f, +0.0f))
    assertSameFloat(+0.0f, fma(+0.0f, +5.0f, -0.0f))
    assertSameFloat(-0.0f, fma(+0.0f, -5.0f, -0.0f))
    assertSameFloat(+0.0f, fma(+5.0f, +0.0f, -0.0f))
    assertSameFloat(-0.0f, fma(-5.0f, +0.0f, -0.0f))

    /* Test cases ported from Go's test suite, under a BSD-style license.
     * https://github.com/golang/go/blob/eb0f49bc956748d26120444f14adfc6fad77e18e/src/math/all_test.go#L2166-L2253
     * License: https://github.com/golang/go/blob/eb0f49bc956748d26120444f14adfc6fad77e18e/LICENSE
     */

    def test(x: Float, y: Float, z: Float, expected: Float): Unit =
      assertSameFloat(expected, fma(x, y, z))

    // Large exponent spread
    test(-1.18329015e-29f, 0.035157196f, -3.9999857f, -3.9999857f)
    test(0.27800223f, 1.1754941e-38f, -6.283335e8f, -6.283335e8f)
    test(-2.0000002f, 32768.242f, -3.376031e38f, -3.376031e38f)
    test(-3.9999998f, 1.359669e-38f, 0.25000003f, 0.25000003f)

    // Effective addition
    test(0.248291f, 1.342515e8f, 6.711115e7f, 1.0044459e8f)
    test(253.99608f, -1.0000001f, -0.24993894f, -254.24605f)
    test(7.999817f, -0.10601559f, -15.995849f, -16.843954f)
    test(4.0000005f, -0.16831821f, -3.3554428e7f, -3.3554428e7f)

    // Effective subtraction
    test(192.00024f, -0.12646483f, 127.99999f, 103.71871f)
    test(-7.25f, -170.03188f, -0.2812519f, 1232.4498f)
    test(-1.0000001f, -0.9953011f, -0.49999997f, 0.49530128f)
    test(4.023437f, 1.4210853e-14f, -7.273884e-15f, 4.9902587e-14f)

    /* Double rounding
     * (x.toDouble * y.toDouble + z.toDouble).toFloat is incorrect because the
     * Double sum rounds to exactly a Float midpoint. The true result can be
     * either closer to zero than the midpoint or farther from it.
     *
     * For example (hand-written):
     *   x * y = (1 + 2^-12)^2 = 1 + 2^-11 + 2^-24 = 0x1.002001p0,
     * which is the exact midpoint between Float 0x1.002000p0 (even) and
     * 0x1.002002p0 (odd; remember 23 bit mantissa). Adding z = 2^-53 (half
     * a Double ULP) puts the true sum strictly above the midpoint, so
     * single rounding must round up to 0x1.002002p0, whereas naive Double
     * addition rounds-to-even back to 0x1.002001p0 and then Float
     * rounds-to-even down to 0x1.002000p0.
     */
    test(1.0002441f, 1.0002441f, 1.110223e-16f, 1.0004884f) // Hand-written case
    test(-1.19209275e-7f, -0.50000006f, 1.0000001f, 1.0000001f)
    test(-0.21875f, -1.9343408e25f, -2.0004885f, 4.2313704e24f)
    test(-2.69e-43f, 3.1884852e38f, -4.2392126e-38f, -8.578598e-5f)
    test(4.272461e-4f, 0.004149436f, 1.1754942e-38f, 1.7728304e-6f)

    // Subnormal result
    test(4.701941e-38f, -5.9604645e-8f, -1.4e-45f, -4.2e-45f)
    test(0.9999999f, 1.1754945e-38f, -1.1754941e-38f, 2.8e-45f)
    test(1.1754941e-38f, -1.19209275e-7f, 7.3466e-40f, 7.34659e-40f)
    test(-5.960805e-8f, -1.1754942e-38f, 1.1754941e-38f, 1.1754942e-38f)

    // Intermediate overflow
    // x*y overflows Float, but x*y + z does not, or z is infinite.
    test(2.5356188e38f, 2.0000002f, -1.7014116e38f, 3.3698266e38f)
    test(1.0734232e19f, -3.6892996e19f, 1.4887353e38f, -2.4714445e38f)
    test(-3.9999998f, -8.507221e37f, PosInf, PosInf)
    test(1.7014118e38f, -3.9999998f, PosInf, PosInf)

    // Overflow
    test(17.999756f, -3.1903549e38f, 4.565776e9f, NegInf)
    test(3.9999998f, -1.7014117e38f, 4.0f, NegInf)
    test(1.7014118e38f, -5.1881473e18f, 6.073713e-5f, NegInf)
    test(1.7014118e38f, 3.6317586e19f, -0.50000006f, PosInf)

    // Finite x and y, but non-finite z
    test(0.99609184f, 1.0f, PosInf, PosInf)
    test(1.0000001f, -4193783.8f, NegInf, NegInf)
    test(10.6767025f, 4.499999f, PosInf, PosInf)
    test(0.035156123f, -7.9999995f, NegInf, NegInf)

    // Special
    test(-0.0f, 1.1754942e-38f, 0, 0)
    test(-0.0f, 1.6777216e7f, -0.0f, -0.0f)
    test(-0.0f, -0.42593068f, -1.22778056e-32f, -1.22778056e-32f)
    test(6.389617e-5f, 8.00389f, -0.0f, 5.114179e-4f)
    test(-0.48437485f, 3.4028235e38f, 0, -1.6482421e38f)
    test(0.49999994f, 2.0f, -0.9999999f, 0)
    test(-0.49999997f, 2.3509884e-38f, 1.1754942e-38f, 0)
    test(-2.3509886e-38f, 0.50000006f, 1.1754944e-38f, -0.0f)
    test(NegInf, -0.0f, 3.4028233e38f, NaN)
    test(PosInf, 7.9999995f, NegInf, NaN)
    test(-1.7014117e38f, PosInf, 6.1467226e-8f, NegInf)
    test(2.251953f, 0, PosInf, PosInf)
    test(9.5367255e-7f, -2.0f, NaN, NaN)

    // Random
    test(9.999998f, -4.5168367e-36f, 2.177252f, 2.177252f)
    test(-1.1754945e-38f, -4.0f, -2.3509886e-38f, 2.3509893e-38f)
    test(-0.25000003f, 7.9999995f, 0.12597704f, -1.8740231f)
    test(-2.3509886e-38f, -7.7499385f, NaN, NaN)

    // Issue https://github.com/golang/go/issues/61130 (exact cancellation)
    test(-1.0f, 1.0f, 1.0f, 0.0f)
    test(1.0f, 1.0f, -1.0f, 0.0f)

    // Issue https://github.com/golang/go/issues/73757
    test(JFloat.MIN_NORMAL, -JFloat.MIN_NORMAL, 0.0f, -0.0f)
    test(-0.0f, 1.0f, 0.0f, 0.0f)
    test(1.0f, -0.0f, 0.0f, 0.0f)
  }

  @Test def cbrt(): Unit = linkTimeIf(moduleKind == WasmModule) {
    assumeFalse("TODO: Math.cbrt for WasmModule", true)
  } {
    assertSameDouble(-0.0, Math.cbrt(-0.0))
    assertSameDouble(0.0, Math.cbrt(0.0))
    assertEquals(3.0, Math.cbrt(27.0), 0.0)
    assertEquals(100.0, Math.cbrt(1000000.0), 0.0)
    assertEquals(1000.0, Math.cbrt(1000000000.0), 0.0)
    assertEquals(-100000000.0, Math.cbrt(-1.0e24), 0.0)
    assertEquals(-4039.0e8, Math.cbrt(-65890311319.0e24), 0.0)
    assertTrue(Math.cbrt(Double.NaN).isNaN)
    assertSameDouble(Double.PositiveInfinity, Math.cbrt(Double.PositiveInfinity))
    assertSameDouble(Double.NegativeInfinity, Math.cbrt(Double.NegativeInfinity))
  }

  @Test def log1p(): Unit = linkTimeIf(moduleKind == WasmModule) {
    assumeFalse("TODO: Math.log1p for WasmModule", true)
  } {
    assertTrue(Math.log1p(-2.0).isNaN)
    assertTrue(Math.log1p(Double.NaN).isNaN)
    assertSameDouble(0.0, Math.log1p(0.0))
    assertSameDouble(-0.0, Math.log1p(-0.0))
    assertTrue(Math.log1p(Double.NaN).isNaN)
    assertSameDouble(Double.PositiveInfinity, Math.log1p(Double.PositiveInfinity))
    assertTrue(Math.log1p(Double.NegativeInfinity).isNaN)
    assertSameDouble(Double.NegativeInfinity, Math.log1p(-1))
  }

  @Test def log10(): Unit = linkTimeIf(moduleKind == WasmModule) {
    assumeFalse("TODO: Math.log10 for WasmModule", true)
  } {
    assertTrue(Math.log10(-230.0).isNaN)
    assertTrue(Math.log10(Double.NaN).isNaN)
    assertSameDouble(Double.NegativeInfinity, Math.log10(0.0))
    assertSameDouble(Double.NegativeInfinity, Math.log10(-0.0))
    assertTrue(Math.log10(Double.NaN).isNaN)
    assertSameDouble(Double.PositiveInfinity, Math.log10(Double.PositiveInfinity))
    assertTrue(Math.log10(Double.NegativeInfinity).isNaN)
  }

  @Test def toDegrees(): Unit = {
    // The precision is not specified for this method
    val epsilon = 1e-14
    assertEquals(57.29577951308232, Math.toDegrees(1.0), epsilon)
    assertEquals(1.0, Math.toDegrees(0.017453292519943295), epsilon)
    assertEquals(360.0, Math.toDegrees(2 * Math.PI), epsilon)
  }

  @Test def toRadians(): Unit = {
    // The precision is not specified for this method
    val epsilon = 1e-14
    assertEquals(0.017453292519943295, Math.toRadians(1.0), epsilon)
    assertEquals(1.0, Math.toRadians(57.29577951308232), epsilon)
    assertEquals(2 * Math.PI, Math.toRadians(360.0), epsilon)
  }

  @Test def signumForDouble(): Unit = {
    assertEquals(1.0, Math.signum(234394.2198273), 0.0)
    assertEquals(-1.0, Math.signum(-124937498.58), 0.0)

    assertSameDouble(0.0, Math.signum(+0.0))
    assertTrue(1 / Math.signum(+0.0) > 0)

    assertSameDouble(-0.0, Math.signum(-0.0))
    assertTrue(1 / Math.signum(-0.0) < 0)

    assertTrue(Math.signum(Double.NaN).isNaN)
  }

  @Test def signumForFloat(): Unit = {
    assertEquals(1.0f, Math.signum(234394.2198273f), 0.0f)
    assertEquals(-1.0f, Math.signum(-124937498.58f), 0.0f)

    assertSameFloat(0.0f, Math.signum(+0.0f))
    assertSameFloat(-0.0f, Math.signum(-0.0f))

    assertTrue(Math.signum(Float.NaN).isNaN)
  }

  @Test def copySignForDouble(): Unit = {
    @noinline
    def testNoinline(expected: Double, x: Double, y: Double): Unit =
      assertSameDouble(expected, Math.copySign(x, y))

    @inline
    def test(expected: Double, x: Double, y: Double): Unit = {
      testNoinline(expected, x, y)
      assertSameDouble(expected, Math.copySign(x, y))
    }

    test(Double.PositiveInfinity, Double.PositiveInfinity, 1.0)
    test(Double.NegativeInfinity, Double.PositiveInfinity, -1.0)
    test(-5.0, 5.0, -0.0)
    test(10.5, -10.5, +0.0)
    test(65.25, 65.25, 52.0)
    test(-65.25, -65.25, -52.0)
    test(-0.0, +0.0, -52.0)
    test(Double.NaN, Double.NaN, -5.0)

    // NaN as sign argument may be considered positive or negative
    val nanSignResult = Math.copySign(-5.0, Double.NaN)
    assertTrue(nanSignResult == 5.0 || nanSignResult == -5.0)

    @noinline def getNaN(): Double = Double.NaN
    val nanSignResult2 = Math.copySign(-5.0, getNaN())
    assertTrue(nanSignResult2 == 5.0 || nanSignResult2 == -5.0)
  }

  @Test def copySignForFloat(): Unit = {
    @noinline
    def testNoinline(expected: Float, x: Float, y: Float): Unit =
      assertSameDouble(expected, Math.copySign(x, y))

    @inline
    def test(expected: Float, x: Float, y: Float): Unit = {
      testNoinline(expected, x, y)
      assertSameDouble(expected, Math.copySign(x, y))
    }

    test(Float.PositiveInfinity, Float.PositiveInfinity, 1.0f)
    test(Float.NegativeInfinity, Float.PositiveInfinity, -1.0f)
    test(-5.0f, 5.0f, -0.0f)
    test(10.5f, -10.5f, +0.0f)
    test(65.25f, 65.25f, 52.0f)
    test(-65.25f, -65.25f, -52.0f)
    test(-0.0f, +0.0f, -52.0f)
    test(Float.NaN, Float.NaN, -5.0f)

    // NaN as sign argument may be considered positive or negative
    val nanSignResult = Math.copySign(-5.0f, Float.NaN)
    assertTrue(nanSignResult == 5.0f || nanSignResult == -5.0f)

    @noinline def getNaN(): Float = Float.NaN
    val nanSignResult2 = Math.copySign(-5.0f, getNaN())
    assertTrue(nanSignResult2 == 5.0f || nanSignResult2 == -5.0f)
  }

  @Test def getExponentForFloat(): Unit = {
    // Specials
    assertEquals(-127, Math.getExponent(0.0f))
    assertEquals(-127, Math.getExponent(-0.0f))
    assertEquals(128, Math.getExponent(Float.PositiveInfinity))
    assertEquals(128, Math.getExponent(Float.NegativeInfinity))
    assertEquals(128, Math.getExponent(Float.NaN))

    // Corner cases
    val MinNormal = java.lang.Float.MIN_NORMAL
    val MaxSubnormal = 1.1754942e-38f
    assertEquals(127, Math.getExponent(Float.MaxValue))
    assertEquals(127, Math.getExponent(Float.MinValue))
    assertEquals(-127, Math.getExponent(-Float.MinPositiveValue))
    assertEquals(-127, Math.getExponent(MaxSubnormal))
    assertEquals(-126, Math.getExponent(-MinNormal))

    // Some regular values
    assertEquals(53, Math.getExponent(9007199300000000.0f))
    assertEquals(0, Math.getExponent(1.0f))
  }

  @Test def getExponentForDouble(): Unit = {
    // Specials
    assertEquals(-1023, Math.getExponent(0.0))
    assertEquals(-1023, Math.getExponent(-0.0))
    assertEquals(1024, Math.getExponent(Double.PositiveInfinity))
    assertEquals(1024, Math.getExponent(Double.NegativeInfinity))
    assertEquals(1024, Math.getExponent(Double.NaN))

    // Corner cases
    val MinNormal = java.lang.Double.MIN_NORMAL
    val MaxSubnormal = 2.225073858507201e-308
    assertEquals(1023, Math.getExponent(Double.MaxValue))
    assertEquals(1023, Math.getExponent(Double.MinValue))
    assertEquals(-1023, Math.getExponent(-Double.MinPositiveValue))
    assertEquals(-1023, Math.getExponent(MaxSubnormal))
    assertEquals(-1022, Math.getExponent(-MinNormal))

    // Some regular values
    assertEquals(52, Math.getExponent(9007199254740991.0))
    assertEquals(0, Math.getExponent(1.0))
  }

  @Test def nextUpForDouble(): Unit = {
    // Specials
    assertSameDouble(Double.MinPositiveValue, Math.nextUp(0.0))
    assertSameDouble(Double.MinPositiveValue, Math.nextUp(-0.0))
    assertSameDouble(Double.PositiveInfinity, Math.nextUp(Double.PositiveInfinity))
    assertSameDouble(Double.MinValue, Math.nextUp(Double.NegativeInfinity))
    assertSameDouble(Double.NaN, Math.nextUp(Double.NaN))

    // Corner cases
    val MinNormal = java.lang.Double.MIN_NORMAL
    val MaxSubnormal = 2.225073858507201e-308
    assertSameDouble(Double.PositiveInfinity, Math.nextUp(Double.MaxValue))
    assertSameDouble(-1.7976931348623155e+308, Math.nextUp(Double.MinValue))
    assertSameDouble(-0.0, Math.nextUp(-Double.MinPositiveValue))
    assertSameDouble(MinNormal, Math.nextUp(MaxSubnormal))
    assertSameDouble(-MaxSubnormal, Math.nextUp(-MinNormal))

    // Try very hard to produce non-canonical NaN's that are corner cases
    @noinline def fromBits(bits: Long): Double = java.lang.Double.longBitsToDouble(bits)

    for (bits <- List(Long.MaxValue, -1L, 0x7ff0000000000001L, 0xfff0000000000001L))
      assertSameDouble(Double.NaN, Math.nextUp(fromBits(bits)))

    // Random values
    assertSameDouble(9007199254740992.0, Math.nextUp(9007199254740991.0))
    assertSameDouble(9007199254740994.0, Math.nextUp(9007199254740992.0))
    assertSameDouble(1.0000000000000002, Math.nextUp(1.0))
  }

  @Test def nextUpForFloat(): Unit = {
    // Specials
    assertSameFloat(Float.MinPositiveValue, Math.nextUp(0.0f))
    assertSameFloat(Float.MinPositiveValue, Math.nextUp(-0.0f))
    assertSameFloat(Float.PositiveInfinity, Math.nextUp(Float.PositiveInfinity))
    assertSameFloat(Float.MinValue, Math.nextUp(Float.NegativeInfinity))
    assertSameFloat(Float.NaN, Math.nextUp(Float.NaN))

    // Corner cases
    val MinNormal = java.lang.Float.MIN_NORMAL
    val MaxSubnormal = 1.1754942e-38f
    assertSameFloat(Float.PositiveInfinity, Math.nextUp(Float.MaxValue))
    assertSameFloat(-3.4028233e38f, Math.nextUp(Float.MinValue))
    assertSameFloat(-0.0f, Math.nextUp(-Float.MinPositiveValue))
    assertSameFloat(MinNormal, Math.nextUp(MaxSubnormal))
    assertSameFloat(-MaxSubnormal, Math.nextUp(-MinNormal))

    // Try very hard to produce non-canonical NaN's that are corner cases
    @noinline def fromBits(bits: Int): Float = java.lang.Float.intBitsToFloat(bits)

    for (bits <- List(Int.MaxValue, -1, 0x7f800001, 0xff800001))
      assertSameFloat(Float.NaN, Math.nextUp(fromBits(bits)))

    // Random values
    assertSameFloat(9007200300000000.0f, Math.nextUp(9007199300000000.0f))
    assertSameFloat(1.0000001f, Math.nextUp(1.0f))
  }

  @Test def nextAfterForDouble(): Unit = {
    assertSameDouble(Double.NaN, Math.nextAfter(Double.NaN, Double.NaN))
    assertSameDouble(Double.NaN, Math.nextAfter(1.0, Double.NaN))
    assertSameDouble(Double.NaN, Math.nextAfter(Double.NaN, 1.0))

    assertSameDouble(0.0, Math.nextAfter(0.0, 0.0))
    assertSameDouble(-0.0, Math.nextAfter(0.0, -0.0))
    assertSameDouble(0.0, Math.nextAfter(-0.0, 0.0))
    assertSameDouble(-0.0, Math.nextAfter(-0.0, -0.0))

    assertSameDouble(Double.PositiveInfinity,
        Math.nextAfter(Double.PositiveInfinity, Double.PositiveInfinity))
    assertSameDouble(Double.NegativeInfinity,
        Math.nextAfter(Double.NegativeInfinity, Double.NegativeInfinity))

    assertSameDouble(Double.NegativeInfinity,
        Math.nextAfter(Double.MinValue, Double.NegativeInfinity))
    assertSameDouble(Double.PositiveInfinity,
        Math.nextAfter(-Double.MinValue, Double.PositiveInfinity))
    assertSameDouble(Double.MaxValue,
        Math.nextAfter(Double.PositiveInfinity, Double.NegativeInfinity))
    assertSameDouble(Double.MinValue,
        Math.nextAfter(Double.NegativeInfinity, Double.PositiveInfinity))
    assertSameDouble(Double.PositiveInfinity,
        Math.nextAfter(Double.MaxValue, Double.PositiveInfinity))
    assertSameDouble(Double.NegativeInfinity,
        Math.nextAfter(-Double.MaxValue, Double.NegativeInfinity))

    assertSameDouble(1.0, Math.nextAfter(1.0, 1.0))
    assertSameDouble(1.0000000000000002, Math.nextAfter(1.0, 2.0))
    assertSameDouble(0.9999999999999999, Math.nextAfter(1.0, 0.5))
  }

  @Test def nextAfterForFloat(): Unit = {
    assertSameFloat(Float.NaN, Math.nextAfter(Float.NaN, Double.NaN))
    assertSameFloat(Float.NaN, Math.nextAfter(1.0f, Double.NaN))
    assertSameFloat(Float.NaN, Math.nextAfter(Float.NaN, 1.0))

    assertSameFloat(0.0f, Math.nextAfter(0.0f, 0.0))
    assertSameFloat(-0.0f, Math.nextAfter(0.0f, -0.0))
    assertSameFloat(0.0f, Math.nextAfter(-0.0f, 0.0))
    assertSameFloat(-0.0f, Math.nextAfter(-0.0f, -0.0))

    assertSameFloat(Float.PositiveInfinity,
        Math.nextAfter(Float.PositiveInfinity, Double.PositiveInfinity))
    assertSameFloat(Float.NegativeInfinity,
        Math.nextAfter(Float.NegativeInfinity, Double.NegativeInfinity))

    assertSameFloat(Float.NegativeInfinity,
        Math.nextAfter(Float.MinValue, Double.NegativeInfinity))
    assertSameFloat(Float.PositiveInfinity,
        Math.nextAfter(-Float.MinValue, Double.PositiveInfinity))
    assertSameFloat(Float.MaxValue,
        Math.nextAfter(Float.PositiveInfinity, Double.NegativeInfinity))
    assertSameFloat(Float.MinValue,
        Math.nextAfter(Float.NegativeInfinity, Double.PositiveInfinity))
    assertSameFloat(Float.PositiveInfinity,
        Math.nextAfter(Float.MaxValue, Double.PositiveInfinity))
    assertSameFloat(Float.NegativeInfinity,
        Math.nextAfter(-Float.MaxValue, Double.NegativeInfinity))

    assertSameFloat(1.0f, Math.nextAfter(1.0f, 1.0))
    assertSameFloat(1.0000001f, Math.nextAfter(1.0f, 2.0))
    assertSameFloat(0.99999994f, Math.nextAfter(1.0f, 0.5))
  }

  @Test def ulpForDouble(): Unit = {
    @noinline
    def test(expected: Double, value: Double): Unit =
      assertSameDouble(s"for value $value", expected, Math.ulp(value))

    // Specials

    test(Double.MinPositiveValue, 0.0)
    test(Double.MinPositiveValue, -0.0)
    test(Double.NaN, Double.NaN)
    test(Double.PositiveInfinity, Double.PositiveInfinity)
    test(Double.PositiveInfinity, Double.NegativeInfinity)

    // Other corner cases

    test(Double.MinPositiveValue, Double.MinPositiveValue)
    test(Double.MinPositiveValue, -Double.MinPositiveValue)
    test(Double.MinPositiveValue, 2.2250738585072009e-308) // max subnormal value
    test(Double.MinPositiveValue, -2.2250738585072009e-308)
    test(Double.MinPositiveValue, 2.2250738585072014e-308) // min normal value
    test(Double.MinPositiveValue, -2.2250738585072014e-308)
    test(Double.MinPositiveValue, 4.4501477170144023e-308) // max value with MinPosValue result
    test(Double.MinPositiveValue, -4.4501477170144023e-308)
    test(1.0e-323, 4.450147717014403e-308) // min value with non-MinPosValue result
    test(1.0e-323, -4.450147717014403e-308)
    test(1.9958403095347198e292, Double.MaxValue)
    test(1.9958403095347198e292, -Double.MaxValue)

    // Some normal values

    test(4.440892098500626e-16, 3.4)
    test(4.440892098500626e-16, -3.4)
    test(4.1718496795330275e93, 3.423e109)
    test(4.1718496795330275e93, -3.423e109)

    // Some subnormal values

    test(Double.MinPositiveValue, 3.4e-317)
    test(Double.MinPositiveValue, -3.4e-317)
    test(Double.MinPositiveValue, 3.423e-319)
    test(Double.MinPositiveValue, -3.423e-319)
  }

  @Test def ulpForFloat(): Unit = {
    @noinline
    def test(expected: Float, value: Float): Unit =
      assertSameFloat(s"for value $value", expected, Math.ulp(value))

    // Specials

    test(Float.MinPositiveValue, 0.0f)
    test(Float.MinPositiveValue, -0.0f)
    test(Float.NaN, Float.NaN)
    test(Float.PositiveInfinity, Float.PositiveInfinity)
    test(Float.PositiveInfinity, Float.NegativeInfinity)

    // Other corner cases

    test(Float.MinPositiveValue, Float.MinPositiveValue)
    test(Float.MinPositiveValue, -Float.MinPositiveValue)
    test(Float.MinPositiveValue, 1.1754942e-38f) // max subnormal value
    test(Float.MinPositiveValue, -1.1754942e-38f)
    test(Float.MinPositiveValue, 1.17549435e-38f) // min normal value
    test(Float.MinPositiveValue, -1.17549435e-38f)
    test(Float.MinPositiveValue, 2.3509886e-38f) // max value with MinPosValue result
    test(Float.MinPositiveValue, -2.3509886e-38f)
    test(2.8e-45f, 2.3509887e-38f) // min value with non-MinPosValue result
    test(2.8e-45f, -2.3509887e-38f)
    test(2.028241e31f, Float.MaxValue)
    test(2.028241e31f, -Float.MaxValue)

    // Some normal values

    test(2.3841858e-7f, 3.4f)
    test(2.3841858e-7f, -3.4f)
    test(3.1691265e29f, 3.423e36f)
    test(3.1691265e29f, -3.423e36f)

    // Some subnormal values

    test(Float.MinPositiveValue, 3.4e-40f)
    test(Float.MinPositiveValue, -3.4e-40f)
    test(Float.MinPositiveValue, 3.42e-43f)
    test(Float.MinPositiveValue, -3.42e-43f)
  }

  @Test def hypot(): Unit = linkTimeIf(moduleKind == WasmModule) {
    assumeFalse("TODO: Math.hypot for WasmModule", true)
  } {
    assertEquals(0.0, Math.hypot(0.0, 0.0), 0.01)
    assertEquals(5.0, Math.hypot(3.0, 4.0), 0.01)
    assertTrue(Math.hypot(3.0, Double.NaN).isNaN)
    assertTrue(Math.hypot(Double.NaN, 3.0).isNaN)
    assertEquals(Double.PositiveInfinity, Math.hypot(Double.NegativeInfinity, 4.0), 0.0)
    assertEquals(Double.PositiveInfinity, Math.hypot(4.0, Double.NegativeInfinity), 0.0)
    assertEquals(Double.PositiveInfinity, Math.hypot(Double.PositiveInfinity, 4.0), 0.0)
    assertEquals(Double.PositiveInfinity, Math.hypot(4.0, Double.PositiveInfinity), 0.0)
    assertSameDouble(0.0, Math.hypot(-0.0, -0.0))
    assertSameDouble(0.0, Math.hypot(0.0, -0.0))
    assertSameDouble(0.0, Math.hypot(-0.0, 0.0))
  }

  @Test def expm1(): Unit = linkTimeIf(moduleKind == WasmModule) {
    assumeFalse("TODO: Math.expm1 for WasmModule", true)
  } {
    assertTrue(1 / Math.expm1(-0.0) < 0)
    assertTrue(1 / Math.expm1(0.0) > 0)
    assertSameDouble(-0.0, Math.expm1(-0.0))
    assertSameDouble(0.0, Math.expm1(0.0))
    assertEquals(19.085536923187668, Math.expm1(3.0), 0.01)
    assertEquals(3269016.3724721107, Math.expm1(15.0), 0.01)
    assertEquals(Double.PositiveInfinity, Math.expm1(1.8e10), 0.0)
    assertEquals(Double.PositiveInfinity, Math.expm1(Double.PositiveInfinity), 0.0)
    assertEquals(-1.0, Math.expm1(Double.NegativeInfinity), 0.01)
    assertEquals(4.9e-324, Math.expm1(4.9e-324), 0.01)
    assertTrue(Math.expm1(Double.NaN).isNaN)
  }

  @Test def sinh(): Unit = linkTimeIf(moduleKind == WasmModule) {
    assumeFalse("TODO: Math.sinh for WasmModule", true)
  } {
    assertEquals(Double.NegativeInfinity, Math.sinh(-1234.56), 0.0)
    assertEquals(Double.PositiveInfinity, Math.sinh(1234.56), 0.0)
    assertSameDouble(0.0, Math.sinh(0.0))
    assertSameDouble(-0.0, Math.sinh(-0.0))
    assertEquals(Double.PositiveInfinity, Math.sinh(Double.PositiveInfinity), 0.0)
    assertEquals(Double.NegativeInfinity, Math.sinh(Double.NegativeInfinity), 0.0)
    assertTrue(Math.sinh(Double.NaN).isNaN)
  }

  @Test def cosh(): Unit = linkTimeIf(moduleKind == WasmModule) {
    assumeFalse("TODO: Math.cosh for WasmModule", true)
  } {
    assertEquals(Double.PositiveInfinity, Math.cosh(-1234.56), 0.0)
    assertEquals(Double.PositiveInfinity, Math.cosh(1234.56), 0.0)
    assertEquals(1.0, Math.cosh(-0.0), 0.01)
    assertEquals(1.0, Math.cosh(0.0), 0.01)
    assertEquals(Double.PositiveInfinity, Math.cosh(Double.PositiveInfinity), 0.0)
    assertEquals(Double.PositiveInfinity, Math.cosh(Double.NegativeInfinity), 0.0)
    assertTrue(Math.cosh(Double.NaN).isNaN)
  }

  @Test def tanh(): Unit = linkTimeIf(moduleKind == WasmModule) {
    assumeFalse("TODO: Math.tanh for WasmModule", true)
  } {
    assertEquals(-1.0, Math.tanh(-1234.56), 0.01)
    assertEquals(-1.0, Math.tanh(-120.56), 0.01)
    assertEquals(1.0, Math.tanh(1234.56), 0.01)
    assertSameDouble(0.0, Math.tanh(0.0))
    assertSameDouble(-0.0, Math.tanh(-0.0))
    assertEquals(1.0, Math.tanh(Double.PositiveInfinity), 0.01)
    assertEquals(-1.0, Math.tanh(Double.NegativeInfinity), 0.01)
    assertTrue(Math.tanh(Double.NaN).isNaN)
  }

  @Test def IEEEremainder(): Unit = {
    import Double.{NaN, PositiveInfinity, NegativeInfinity}
    import Math.{IEEEremainder => rem}
    import JDouble.{toHexString => hex}

    // Specials

    /* JavaDoc:
     * > If either argument is NaN, or the first argument is infinite, or the
     * > second argument is positive zero or negative zero, then the result is NaN.
     */

    for (x <- List(0.0, -0.0, NaN, PositiveInfinity, NegativeInfinity, 5.0, -5.0)) {
      assertSameDouble(NaN, rem(NaN, x))
      assertSameDouble(NaN, rem(x, NaN))
      assertSameDouble(NaN, rem(PositiveInfinity, x))
      assertSameDouble(NaN, rem(NegativeInfinity, x))
      assertSameDouble(NaN, rem(x, +0.0))
      assertSameDouble(NaN, rem(x, -0.0))
    }

    /* JavaDoc:
     * > If the first argument is finite and the second argument is infinite,
     * > then the result is the same as the first argument.
     */

    for (x <- List(0.0, -0.0, 5.0, -5.0)) {
      assertSameDouble(x, rem(x, PositiveInfinity))
      assertSameDouble(x, rem(x, NegativeInfinity))
    }

    /* Regular values. Tests ported from Python:
     * https://github.com/python/cpython/blob/4ef30a5871db2043712945e64f33af81938d68dc/Lib/test/test_math.py#L1779-L1864
     * Licensed under the Python Software Foundation License Version 2.
     */

    // triples (x, y, remainder(x, y)) in hexadecimal form.
    val testCases: List[(String, String, String)] = List(
      // Remainders modulo 1, showing the ties-to-even behaviour.
      ("0x4.0p0", "1.0", " 0x0.0p0"),
      ("0x3.8p0", "1.0", "-0x0.8p0"),
      ("0x3.0p0", "1.0", " 0x0.0p0"),
      ("0x2.8p0", "1.0", " 0x0.8p0"),
      ("0x2.0p0", "1.0", " 0x0.0p0"),
      ("0x1.8p0", "1.0", "-0x0.8p0"),
      ("0x1.0p0", "1.0", " 0x0.0p0"),
      ("0x0.8p0", "1.0", " 0x0.8p0"),
      ("0x0.0p0", "1.0", " 0x0.0p0"),

      // Other simple cases
      ("0x1.0p0", "0x0.cp0", " 0x0.4p0"),
      ("0x1.4p0", "0x0.cp0", "-0x0.4p0"),

      // Reductions modulo 2*pi
      ("0x0.0p+0", "0x1.921fb54442d18p+2", "0x0.0p+0"),
      ("0x1.921fb54442d18p+0", "0x1.921fb54442d18p+2", " 0x1.921fb54442d18p+0"),
      ("0x1.921fb54442d17p+1", "0x1.921fb54442d18p+2", " 0x1.921fb54442d17p+1"),
      ("0x1.921fb54442d18p+1", "0x1.921fb54442d18p+2", " 0x1.921fb54442d18p+1"),
      ("0x1.921fb54442d19p+1", "0x1.921fb54442d18p+2", "-0x1.921fb54442d17p+1"),
      ("0x1.921fb54442d17p+2", "0x1.921fb54442d18p+2", "-0x0.0000000000001p+2"),
      ("0x1.921fb54442d18p+2", "0x1.921fb54442d18p+2", " 0x0p0"),
      ("0x1.921fb54442d19p+2", "0x1.921fb54442d18p+2", " 0x0.0000000000001p+2"),
      ("0x1.2d97c7f3321d1p+3", "0x1.921fb54442d18p+2", " 0x1.921fb54442d14p+1"),
      ("0x1.2d97c7f3321d2p+3", "0x1.921fb54442d18p+2", "-0x1.921fb54442d18p+1"),
      ("0x1.2d97c7f3321d3p+3", "0x1.921fb54442d18p+2", "-0x1.921fb54442d14p+1"),
      ("0x1.921fb54442d17p+3", "0x1.921fb54442d18p+2", "-0x0.0000000000001p+3"),
      ("0x1.921fb54442d18p+3", "0x1.921fb54442d18p+2", " 0x0p0"),
      ("0x1.921fb54442d19p+3", "0x1.921fb54442d18p+2", " 0x0.0000000000001p+3"),
      ("0x1.f6a7a2955385dp+3", "0x1.921fb54442d18p+2", " 0x1.921fb54442d14p+1"),
      ("0x1.f6a7a2955385ep+3", "0x1.921fb54442d18p+2", " 0x1.921fb54442d18p+1"),
      ("0x1.f6a7a2955385fp+3", "0x1.921fb54442d18p+2", "-0x1.921fb54442d14p+1"),
      ("0x1.1475cc9eedf00p+5", "0x1.921fb54442d18p+2", " 0x1.921fb54442d10p+1"),
      ("0x1.1475cc9eedf01p+5", "0x1.921fb54442d18p+2", "-0x1.921fb54442d10p+1"),

      // Huge modulus, to check that the underlying algorithm doesn't rely on 2.0 * modulus being representable.
      ("0x1.dp+1023", "0x1.4p+1023", " 0x0.9p+1023"),
      ("0x1.ep+1023", "0x1.4p+1023", "-0x0.ap+1023"),
      ("0x1.fp+1023", "0x1.4p+1023", "-0x0.9p+1023")
    )

    for ((xStr, yStr, expectedStr) <- testCases) {
      val x = JDouble.parseDouble(xStr)
      val y = JDouble.parseDouble(yStr)
      val expected = JDouble.parseDouble(expectedStr)
      assertSameDouble(s"${hex(x)} rem ${hex(y)}", expected, rem(x, y))
      assertSameDouble(s"${hex(-x)} rem ${hex(y)}", -expected, rem(-x, y))
      assertSameDouble(s"${hex(x)} rem ${hex(-y)}", expected, rem(x, -y))
      assertSameDouble(s"${hex(-x)} rem ${hex(-y)}", -expected, rem(-x, -y))
    }

    /* Test tiny subnormal modulus: there's potential for
     * getting the implementation wrong here (for example,
     * by assuming that modulus/2 is exactly representable).
     */
    for (n <- -25 to 25 if n != 0) {
      val y = n * Double.MinPositiveValue
      for (m <- 0 until 100) {
        val x = m * Double.MinPositiveValue
        val expectedInt = m - n * Math.rint(m.toDouble / n.toDouble).toInt
        val expected = expectedInt * Double.MinPositiveValue
        assertSameDouble(s"$m, $n, ${hex(x)} rem ${hex(y)}", expected, rem(x, y))
        assertSameDouble(s"$m, $n, ${hex(-x)} rem ${hex(y)}", -expected, rem(-x, y))
        assertSameDouble(s"$m, $n, ${hex(x)} rem ${hex(-y)}", expected, rem(x, -y))
        assertSameDouble(s"$m, $n, ${hex(-x)} rem ${hex(-y)}", -expected, rem(-x, -y))
      }
    }
  }

  @Test def rintForDouble(): Unit = {
    @noinline
    def testNoInline(expected: Double, value: Double): Unit =
      assertSameDouble(expected, Math.rint(value))

    @inline
    def test(expected: Double, value: Double): Unit = {
      testNoInline(expected, value)
      assertSameDouble(expected, Math.rint(value))
    }

    val intLimit = (1L << 52).toDouble
    val halfIntLimit = (1L << 51).toDouble
    val doubleIntLimit = (1L << 53).toDouble

    // Specials
    test(+0.0, +0.0)
    test(-0.0, -0.0)
    test(Double.PositiveInfinity, Double.PositiveInfinity)
    test(Double.NegativeInfinity, Double.NegativeInfinity)
    test(Double.NaN, Double.NaN)

    // Positive values
    test(+0.0, Double.MinPositiveValue)
    test(+0.0, java.lang.Double.MIN_NORMAL)
    test(+0.0, 0.1)
    test(+0.0, 0.5)
    test(1.0, 0.5000000000000001)
    test(1.0, 0.999)
    test(1.0, 1.4999999999999998)
    test(2.0, 1.5)
    test(2.0, 2.0)
    test(2.0, 2.1)
    test(2.0, 2.5)
    test(3.0, 2.75)
    test(3.0, 3.25)
    test(4.0, 3.5)
    test(4.0, 3.75)
    test(halfIntLimit - 2.0, halfIntLimit - 1.5)
    test(halfIntLimit - 1.0, halfIntLimit - 1.25)
    test(halfIntLimit - 1.0, halfIntLimit - 1.0)
    test(halfIntLimit - 1.0, halfIntLimit - 0.75)
    test(halfIntLimit, halfIntLimit - 0.5)
    test(halfIntLimit, halfIntLimit - 0.25)
    test(halfIntLimit, halfIntLimit)
    test(halfIntLimit, halfIntLimit + 0.25)
    test(halfIntLimit, halfIntLimit + 0.5)
    test(halfIntLimit + 1.0, halfIntLimit + 0.75)
    test(halfIntLimit + 1.0, halfIntLimit + 1.0)
    test(halfIntLimit + 1.0, halfIntLimit + 1.25)
    test(halfIntLimit + 2.0, halfIntLimit + 1.5)
    test(intLimit - 2.0, intLimit - 1.5)
    test(intLimit - 1.0, intLimit - 1.0)
    test(intLimit, intLimit - 0.5)
    test(intLimit, intLimit)

    val largeIntegers = List(
      // corner cases just above intLimit
      intLimit + 1.0,
      intLimit + 2.0,
      intLimit + 3.0,
      intLimit + 4.0,
      // corner cases around doubleIntLimit
      doubleIntLimit - 4.0,
      doubleIntLimit - 3.0,
      doubleIntLimit - 2.0,
      doubleIntLimit - 1.0,
      doubleIntLimit,
      doubleIntLimit + 2.0,
      doubleIntLimit + 4.0,
      doubleIntLimit + 6.0,
      doubleIntLimit + 8.0,
      doubleIntLimit + 16.0,
      Double.MaxValue
    )
    for (x <- largeIntegers)
      test(x, x)

    // Negative values
    test(-0.0, -Double.MinPositiveValue)
    test(-0.0, -java.lang.Double.MIN_NORMAL)
    test(-0.0, -0.1)
    test(-0.0, -0.5)
    test(-1.0, -0.5000000000000001)
    test(-1.0, -0.999)
    test(-1.0, -1.4999999999999998)
    test(-2.0, -1.5)
    test(-2.0, -2.0)
    test(-2.0, -2.1)
    test(-2.0, -2.5)
    test(-3.0, -2.75)
    test(-3.0, -3.25)
    test(-4.0, -3.5)
    test(-4.0, -3.75)
    test(-(halfIntLimit - 2.0), -(halfIntLimit - 1.5))
    test(-(halfIntLimit - 1.0), -(halfIntLimit - 1.25))
    test(-(halfIntLimit - 1.0), -(halfIntLimit - 1.0))
    test(-(halfIntLimit - 1.0), -(halfIntLimit - 0.75))
    test(-halfIntLimit, -(halfIntLimit - 0.5))
    test(-halfIntLimit, -(halfIntLimit - 0.25))
    test(-halfIntLimit, -halfIntLimit)
    test(-halfIntLimit, -(halfIntLimit + 0.25))
    test(-halfIntLimit, -(halfIntLimit + 0.5))
    test(-(halfIntLimit + 1.0), -(halfIntLimit + 0.75))
    test(-(halfIntLimit + 1.0), -(halfIntLimit + 1.0))
    test(-(halfIntLimit + 1.0), -(halfIntLimit + 1.25))
    test(-(halfIntLimit + 2.0), -(halfIntLimit + 1.5))
    test(-(intLimit - 2.0), -(intLimit - 1.5))
    test(-(intLimit - 1.0), -(intLimit - 1.0))
    test(-intLimit, -(intLimit - 0.5))
    test(-intLimit, -intLimit)

    for (x <- largeIntegers)
      test(-x, -x)
  }

  @Test def rintForFloat(): Unit = {
    // Math.rint(float.toDouble).toFloat is subject to an optimization

    @inline def floatRint(x: Float): Float = Math.rint(x.toDouble).toFloat

    @noinline
    def testNoInline(expected: Float, value: Float): Unit =
      assertSameFloat(expected, floatRint(value))

    @inline
    def test(expected: Float, value: Float): Unit = {
      testNoInline(expected, value)
      assertSameFloat(expected, floatRint(value))
    }

    val intLimit = 1 << 23
    val halfIntLimit = 1 << 22
    val doubleIntLimit = 1 << 24

    // Specials
    test(+0.0f, +0.0f)
    test(-0.0f, -0.0f)
    test(Float.PositiveInfinity, Float.PositiveInfinity)
    test(Float.NegativeInfinity, Float.NegativeInfinity)
    test(Float.NaN, Float.NaN)

    // Positive values
    test(+0.0f, Float.MinPositiveValue)
    test(+0.0f, java.lang.Float.MIN_NORMAL)
    test(+0.0f, 0.1f)
    test(+0.0f, 0.5f)
    test(1.0f, 0.50000006f)
    test(1.0f, 0.999f)
    test(1.0f, 1.4999999f)
    test(2.0f, 1.5f)
    test(2.0f, 2.0f)
    test(2.0f, 2.1f)
    test(2.0f, 2.5f)
    test(3.0f, 2.75f)
    test(3.0f, 3.25f)
    test(4.0f, 3.5f)
    test(4.0f, 3.75f)
    test(halfIntLimit - 2.0f, halfIntLimit - 1.5f)
    test(halfIntLimit - 1.0f, halfIntLimit - 1.25f)
    test(halfIntLimit - 1.0f, halfIntLimit - 1.0f)
    test(halfIntLimit - 1.0f, halfIntLimit - 0.75f)
    test(halfIntLimit, halfIntLimit - 0.5f)
    test(halfIntLimit, halfIntLimit - 0.25f)
    test(halfIntLimit, halfIntLimit)
    test(halfIntLimit, halfIntLimit + 0.25f)
    test(halfIntLimit, halfIntLimit + 0.5f)
    test(halfIntLimit + 1.0f, halfIntLimit + 0.75f)
    test(halfIntLimit + 1.0f, halfIntLimit + 1.0f)
    test(halfIntLimit + 1.0f, halfIntLimit + 1.25f)
    test(halfIntLimit + 2.0f, halfIntLimit + 1.5f)
    test(intLimit - 2.0f, intLimit - 1.5f)
    test(intLimit - 1.0f, intLimit - 1.0f)
    test(intLimit, intLimit - 0.5f)
    test(intLimit, intLimit)

    val largeIntegers = List(
      // corner cases just above intLimit
      intLimit + 1.0f,
      intLimit + 2.0f,
      intLimit + 3.0f,
      intLimit + 4.0f,
      // corner cases around doubleIntLimit
      doubleIntLimit - 4.0f,
      doubleIntLimit - 3.0f,
      doubleIntLimit - 2.0f,
      doubleIntLimit - 1.0f,
      doubleIntLimit,
      doubleIntLimit + 2.0f,
      doubleIntLimit + 4.0f,
      doubleIntLimit + 6.0f,
      doubleIntLimit + 8.0f,
      doubleIntLimit + 16.0f,
      Float.MaxValue
    )
    for (x <- largeIntegers)
      test(x, x)

    // Negative values
    test(-0.0f, -Float.MinPositiveValue)
    test(-0.0f, -java.lang.Float.MIN_NORMAL)
    test(-0.0f, -0.1f)
    test(-0.0f, -0.5f)
    test(-1.0f, -0.50000006f)
    test(-1.0f, -0.999f)
    test(-1.0f, -1.4999999f)
    test(-2.0f, -1.5f)
    test(-2.0f, -2.0f)
    test(-2.0f, -2.1f)
    test(-2.0f, -2.5f)
    test(-3.0f, -2.75f)
    test(-3.0f, -3.25f)
    test(-4.0f, -3.5f)
    test(-4.0f, -3.75f)
    test(-(halfIntLimit - 2.0f), -(halfIntLimit - 1.5f))
    test(-(halfIntLimit - 1.0f), -(halfIntLimit - 1.25f))
    test(-(halfIntLimit - 1.0f), -(halfIntLimit - 1.0f))
    test(-(halfIntLimit - 1.0f), -(halfIntLimit - 0.75f))
    test(-halfIntLimit, -(halfIntLimit - 0.5f))
    test(-halfIntLimit, -(halfIntLimit - 0.25f))
    test(-halfIntLimit, -halfIntLimit)
    test(-halfIntLimit, -(halfIntLimit + 0.25f))
    test(-halfIntLimit, -(halfIntLimit + 0.5f))
    test(-(halfIntLimit + 1.0f), -(halfIntLimit + 0.75f))
    test(-(halfIntLimit + 1.0f), -(halfIntLimit + 1.0f))
    test(-(halfIntLimit + 1.0f), -(halfIntLimit + 1.25f))
    test(-(halfIntLimit + 2.0f), -(halfIntLimit + 1.5f))
    test(-(intLimit - 2.0f), -(intLimit - 1.5f))
    test(-(intLimit - 1.0f), -(intLimit - 1.0f))
    test(-intLimit, -(intLimit - 0.5f))
    test(-intLimit, -intLimit)

    for (x <- largeIntegers)
      test(-x, -x)
  }

  @Test def roundForDouble(): Unit = {
    import Math.round

    val intLimit = 1L << 52
    val halfIntLimit = 1L << 51
    val doubleIntLimit = 1L << 53

    // Specials
    assertEquals(0L, round(+0.0))
    assertEquals(0L, round(-0.0))
    assertEquals(Long.MaxValue, round(Double.PositiveInfinity))
    assertEquals(Long.MinValue, round(Double.NegativeInfinity))
    assertEquals(0L, round(Double.NaN))

    // Positive values
    assertEquals(0L, round(Double.MinPositiveValue))
    assertEquals(0L, round(java.lang.Double.MIN_NORMAL))
    assertEquals(0L, round(0.1))
    assertEquals(1L, round(0.5))
    assertEquals(1L, round(0.5000000000000001))
    assertEquals(1L, round(0.999))
    assertEquals(1L, round(1.4999999999999998))
    assertEquals(2L, round(1.5))
    assertEquals(2L, round(2.0))
    assertEquals(2L, round(2.1))
    assertEquals(3L, round(2.5))
    assertEquals(3L, round(2.75))
    assertEquals(3L, round(3.25))
    assertEquals(4L, round(3.5))
    assertEquals(4L, round(3.75))
    assertEquals(halfIntLimit - 2L, round(halfIntLimit - 1.75))
    assertEquals(halfIntLimit - 1L, round(halfIntLimit - 1.5))
    assertEquals(halfIntLimit - 1L, round(halfIntLimit - 1.25))
    assertEquals(halfIntLimit - 1L, round(halfIntLimit - 1.0))
    assertEquals(halfIntLimit - 1L, round(halfIntLimit - 0.75))
    assertEquals(halfIntLimit, round(halfIntLimit - 0.5))
    assertEquals(halfIntLimit, round(halfIntLimit - 0.25))
    assertEquals(halfIntLimit, round(halfIntLimit.toDouble))
    assertEquals(halfIntLimit, round(halfIntLimit + 0.25))
    assertEquals(halfIntLimit + 1L, round(halfIntLimit + 0.5))
    assertEquals(halfIntLimit + 1L, round(halfIntLimit + 0.75))
    assertEquals(halfIntLimit + 1L, round(halfIntLimit + 1.0))
    assertEquals(halfIntLimit + 1L, round(halfIntLimit + 1.25))
    assertEquals(halfIntLimit + 2L, round(halfIntLimit + 1.5))
    assertEquals(intLimit - 2L, round(intLimit - 2.0))
    assertEquals(intLimit - 1L, round(intLimit - 1.5))
    assertEquals(intLimit - 1L, round(intLimit - 1.0))
    assertEquals(intLimit, round(intLimit - 0.5))
    assertEquals(intLimit, round(intLimit.toDouble))

    val largeIntegers = List(
      // corner cases just above intLimit
      intLimit + 1L,
      intLimit + 2L,
      intLimit + 3L,
      intLimit + 4L,
      // corner cases around doubleIntLimit
      doubleIntLimit - 4L,
      doubleIntLimit - 3L,
      doubleIntLimit - 2L,
      doubleIntLimit - 1L,
      doubleIntLimit,
      doubleIntLimit + 2L,
      doubleIntLimit + 4L,
      doubleIntLimit + 6L,
      doubleIntLimit + 8L,
      // largest long value that is also a double
      9223372036854774784L
    )
    for (x <- largeIntegers)
      assertEquals(x, round(x.toDouble))

    val tooLargeIntegers = List(
      9.223372036854776e18, // 2^63
      9.223372036854778e18, // next up after 2^63
      1.8446744073709552e19, // 2^64
      1.8446744073709556e19, // next up after 2^64
      3.4028236692093846e38, // 2^128
      Double.MaxValue
    )
    for (x <- tooLargeIntegers)
      assertEquals(Long.MaxValue, round(x.toDouble))

    // Negative values
    assertEquals(0L, round(-Double.MinPositiveValue))
    assertEquals(0L, round(-java.lang.Double.MIN_NORMAL))
    assertEquals(0L, round(-0.1))
    assertEquals(0L, round(-0.5))
    assertEquals(-1L, round(-0.5000000000000001))
    assertEquals(-1L, round(-0.999))
    assertEquals(-1L, round(-1.4999999999999998))
    assertEquals(-1L, round(-1.5))
    assertEquals(-2L, round(-2.0))
    assertEquals(-2L, round(-2.1))
    assertEquals(-2L, round(-2.5))
    assertEquals(-3L, round(-2.75))
    assertEquals(-3L, round(-3.25))
    assertEquals(-3L, round(-3.5))
    assertEquals(-4L, round(-3.75))
    assertEquals(-(halfIntLimit - 2L), round(-(halfIntLimit - 1.75)))
    assertEquals(-(halfIntLimit - 2L), round(-(halfIntLimit - 1.5)))
    assertEquals(-(halfIntLimit - 1L), round(-(halfIntLimit - 1.25)))
    assertEquals(-(halfIntLimit - 1L), round(-(halfIntLimit - 1.0)))
    assertEquals(-(halfIntLimit - 1L), round(-(halfIntLimit - 0.75)))
    assertEquals(-(halfIntLimit - 1L), round(-(halfIntLimit - 0.5)))
    assertEquals(-halfIntLimit, round(-(halfIntLimit - 0.25)))
    assertEquals(-halfIntLimit, round(-halfIntLimit.toDouble))
    assertEquals(-halfIntLimit, round(-(halfIntLimit + 0.25)))
    assertEquals(-halfIntLimit, round(-(halfIntLimit + 0.5)))
    assertEquals(-(halfIntLimit + 1L), round(-(halfIntLimit + 0.75)))
    assertEquals(-(halfIntLimit + 1L), round(-(halfIntLimit + 1.0)))
    assertEquals(-(halfIntLimit + 1L), round(-(halfIntLimit + 1.25)))
    assertEquals(-(halfIntLimit + 1L), round(-(halfIntLimit + 1.5)))
    assertEquals(-(halfIntLimit + 2L), round(-(halfIntLimit + 1.75)))
    assertEquals(-(intLimit - 2L), round(-(intLimit - 2.0)))
    assertEquals(-(intLimit - 2L), round(-(intLimit - 1.5)))
    assertEquals(-(intLimit - 1L), round(-(intLimit - 1.0)))
    assertEquals(-(intLimit - 1L), round(-(intLimit - 0.5)))
    assertEquals(-intLimit, round(-intLimit.toDouble))

    for (x <- largeIntegers)
      assertEquals(-x, round(-x.toDouble))

    for (x <- tooLargeIntegers) // includes -2^63, which is not actually too large
      assertEquals(Long.MinValue, round(-x))
  }

  @Test def roundForFloat(): Unit = {
    import Math.round

    val intLimit = 1 << 23
    val halfIntLimit = 1 << 22
    val doubleIntLimit = 1 << 24

    // Specials
    assertEquals(0, round(+0.0f))
    assertEquals(0, round(-0.0f))
    assertEquals(Int.MaxValue, round(Float.PositiveInfinity))
    assertEquals(Int.MinValue, round(Float.NegativeInfinity))
    assertEquals(0, round(Double.NaN))

    // Positive values
    assertEquals(0, round(Float.MinPositiveValue))
    assertEquals(0, round(java.lang.Float.MIN_NORMAL))
    assertEquals(0, round(0.1f))
    assertEquals(1, round(0.5f))
    assertEquals(1, round(0.50000006f))
    assertEquals(1, round(0.999f))
    assertEquals(1, round(1.4999999f))
    assertEquals(2, round(1.5f))
    assertEquals(2, round(2.0f))
    assertEquals(2, round(2.1f))
    assertEquals(3, round(2.5f))
    assertEquals(3, round(2.75f))
    assertEquals(3, round(3.25f))
    assertEquals(4, round(3.5f))
    assertEquals(4, round(3.75f))
    assertEquals(halfIntLimit - 2, round(halfIntLimit - 1.75f))
    assertEquals(halfIntLimit - 1, round(halfIntLimit - 1.5f))
    assertEquals(halfIntLimit - 1, round(halfIntLimit - 1.25f))
    assertEquals(halfIntLimit - 1, round(halfIntLimit - 1.0f))
    assertEquals(halfIntLimit - 1, round(halfIntLimit - 0.75f))
    assertEquals(halfIntLimit, round(halfIntLimit - 0.5f))
    assertEquals(halfIntLimit, round(halfIntLimit - 0.25f))
    assertEquals(halfIntLimit, round(halfIntLimit.toFloat))
    assertEquals(halfIntLimit, round(halfIntLimit + 0.25f))
    assertEquals(halfIntLimit + 1, round(halfIntLimit + 0.5f))
    assertEquals(halfIntLimit + 1, round(halfIntLimit + 0.75f))
    assertEquals(halfIntLimit + 1, round(halfIntLimit + 1.0f))
    assertEquals(halfIntLimit + 1, round(halfIntLimit + 1.25f))
    assertEquals(halfIntLimit + 2, round(halfIntLimit + 1.5f))
    assertEquals(intLimit - 2, round(intLimit - 2.0f))
    assertEquals(intLimit - 1, round(intLimit - 1.5f))
    assertEquals(intLimit - 1, round(intLimit - 1.0f))
    assertEquals(intLimit, round(intLimit - 0.5f))
    assertEquals(intLimit, round(intLimit.toFloat))

    val largeIntegers = List(
      // corner cases just above intLimit
      intLimit + 1,
      intLimit + 2,
      intLimit + 3,
      intLimit + 4,
      // corner cases around doubleIntLimit
      doubleIntLimit - 4,
      doubleIntLimit - 3,
      doubleIntLimit - 2,
      doubleIntLimit - 1,
      doubleIntLimit,
      doubleIntLimit + 2,
      doubleIntLimit + 4,
      doubleIntLimit + 6,
      doubleIntLimit + 8,
      // largest int value that is also a float
      214748352
    )
    for (x <- largeIntegers)
      assertEquals(x, round(x.toFloat))

    val tooLargeIntegers = List(
      2.14748365e9f, // 2^31
      2.1474839e9f, // next up after 2^31
      4.2949673e9f, // 2^32
      4.2949678e9f, // next up after 2^32
      1.8446744e19f, // 2^64
      Float.MaxValue
    )
    for (x <- tooLargeIntegers)
      assertEquals(Int.MaxValue, round(x.toFloat))

    // Negative values
    assertEquals(0, round(-Float.MinPositiveValue))
    assertEquals(0, round(-java.lang.Float.MIN_NORMAL))
    assertEquals(0, round(-0.1f))
    assertEquals(0, round(-0.5f))
    assertEquals(-1, round(-0.50000006f))
    assertEquals(-1, round(-0.999f))
    assertEquals(-1, round(-1.4999999f))
    assertEquals(-1, round(-1.5f))
    assertEquals(-2, round(-2.0f))
    assertEquals(-2, round(-2.1f))
    assertEquals(-2, round(-2.5f))
    assertEquals(-3, round(-2.75f))
    assertEquals(-3, round(-3.25f))
    assertEquals(-3, round(-3.5f))
    assertEquals(-4, round(-3.75f))
    assertEquals(-(halfIntLimit - 2), round(-(halfIntLimit - 1.75f)))
    assertEquals(-(halfIntLimit - 2), round(-(halfIntLimit - 1.5f)))
    assertEquals(-(halfIntLimit - 1), round(-(halfIntLimit - 1.25f)))
    assertEquals(-(halfIntLimit - 1), round(-(halfIntLimit - 1.0f)))
    assertEquals(-(halfIntLimit - 1), round(-(halfIntLimit - 0.75f)))
    assertEquals(-(halfIntLimit - 1), round(-(halfIntLimit - 0.5f)))
    assertEquals(-halfIntLimit, round(-(halfIntLimit - 0.25f)))
    assertEquals(-halfIntLimit, round(-halfIntLimit.toFloat))
    assertEquals(-halfIntLimit, round(-(halfIntLimit + 0.25f)))
    assertEquals(-halfIntLimit, round(-(halfIntLimit + 0.5f)))
    assertEquals(-(halfIntLimit + 1), round(-(halfIntLimit + 0.75f)))
    assertEquals(-(halfIntLimit + 1), round(-(halfIntLimit + 1.0f)))
    assertEquals(-(halfIntLimit + 1), round(-(halfIntLimit + 1.25f)))
    assertEquals(-(halfIntLimit + 1), round(-(halfIntLimit + 1.5f)))
    assertEquals(-(halfIntLimit + 2), round(-(halfIntLimit + 1.75f)))
    assertEquals(-(intLimit - 2), round(-(intLimit - 2.0f)))
    assertEquals(-(intLimit - 2), round(-(intLimit - 1.5f)))
    assertEquals(-(intLimit - 1), round(-(intLimit - 1.0f)))
    assertEquals(-(intLimit - 1), round(-(intLimit - 0.5f)))
    assertEquals(-intLimit, round(-intLimit.toFloat))

    for (x <- largeIntegers)
      assertEquals(-x, round(-x.toFloat))

    for (x <- tooLargeIntegers) // includes -2^31, which is not actually too large
      assertEquals(Int.MinValue, round(-x))
  }

  @Test def addExact(): Unit = {
    assertEquals(0, Math.addExact(0, 0))
    assertEquals(1, Math.addExact(0, 1))
    assertEquals(1, Math.addExact(1, 0))
    assertEquals(-1, Math.addExact(0, -1))
    assertEquals(-1, Math.addExact(-1, 0))
    assertEquals(0, Math.addExact(1, -1))
    assertEquals(0, Math.addExact(-1, 1))
    assertEquals(Int.MinValue, Math.addExact(Int.MinValue, 0))
    assertEquals(Int.MinValue, Math.addExact(0, Int.MinValue))
    assertEquals(-2147483647, Math.addExact(Int.MinValue, 1))
    assertEquals(-2147483647, Math.addExact(1, Int.MinValue))
    assertEquals(Int.MinValue, Math.addExact(-1, -2147483647))
    assertEquals(Int.MinValue, Math.addExact(-2147483647, -1))
    assertEquals(Int.MaxValue, Math.addExact(Int.MaxValue, 0))
    assertEquals(Int.MaxValue, Math.addExact(0, Int.MaxValue))
    assertEquals(2147483646, Math.addExact(Int.MaxValue, -1))
    assertEquals(2147483646, Math.addExact(-1, Int.MaxValue))
    assertEquals(Int.MaxValue, Math.addExact(2147483646, 1))
    assertEquals(Int.MaxValue, Math.addExact(1, 2147483646))
    assertEquals(Int.MinValue, Math.addExact(-1073741824, -1073741824))

    assertThrows(classOf[ArithmeticException], Math.addExact(Int.MinValue, -1))
    assertThrows(classOf[ArithmeticException], Math.addExact(-1, Int.MinValue))
    assertThrows(classOf[ArithmeticException], Math.addExact(Int.MinValue, Int.MinValue))
    assertThrows(classOf[ArithmeticException], Math.addExact(Int.MaxValue, 1))
    assertThrows(classOf[ArithmeticException], Math.addExact(1, Int.MaxValue))
    assertThrows(classOf[ArithmeticException], Math.addExact(Int.MaxValue, Int.MaxValue))
    assertThrows(classOf[ArithmeticException], Math.addExact(1073741824, 1073741824))

    assertEquals(0L, Math.addExact(0L, 0L))
    assertEquals(1L, Math.addExact(0L, 1L))
    assertEquals(1L, Math.addExact(1L, 0L))
    assertEquals(-1L, Math.addExact(0L, -1L))
    assertEquals(-1L, Math.addExact(-1L, 0L))
    assertEquals(0L, Math.addExact(1L, -1L))
    assertEquals(0L, Math.addExact(-1L, 1L))
    assertEquals(Long.MinValue, Math.addExact(Long.MinValue, 0))
    assertEquals(Long.MinValue, Math.addExact(0, Long.MinValue))
    assertEquals(-9223372036854775807L, Math.addExact(Long.MinValue, 1))
    assertEquals(-9223372036854775807L, Math.addExact(1, Long.MinValue))
    assertEquals(Long.MinValue, Math.addExact(-9223372036854775807L, -1))
    assertEquals(Long.MinValue, Math.addExact(-1, -9223372036854775807L))
    assertEquals(Long.MaxValue, Math.addExact(Long.MaxValue, 0))
    assertEquals(Long.MaxValue, Math.addExact(0, Long.MaxValue))
    assertEquals(9223372036854775806L, Math.addExact(Long.MaxValue, -1))
    assertEquals(9223372036854775806L, Math.addExact(-1, Long.MaxValue))
    assertEquals(Long.MaxValue, Math.addExact(9223372036854775806L, 1))
    assertEquals(Long.MaxValue, Math.addExact(1, 9223372036854775806L))
    assertEquals(Long.MinValue, Math.addExact(-4611686018427387904L, -4611686018427387904L))

    assertThrows(classOf[ArithmeticException], Math.addExact(Long.MinValue, -1))
    assertThrows(classOf[ArithmeticException], Math.addExact(-1, Long.MinValue))
    assertThrows(classOf[ArithmeticException], Math.addExact(Long.MinValue, Long.MinValue))
    assertThrows(classOf[ArithmeticException], Math.addExact(Long.MaxValue, 1))
    assertThrows(classOf[ArithmeticException], Math.addExact(1, Long.MaxValue))
    assertThrows(classOf[ArithmeticException], Math.addExact(Long.MaxValue, Long.MaxValue))
    assertThrows(
        classOf[ArithmeticException], Math.addExact(4611686018427387904L, 4611686018427387904L))
  }

  @Test def subtractExact(): Unit = {
    assertEquals(0, Math.subtractExact(0, 0))
    assertEquals(1, Math.subtractExact(1, 0))
    assertEquals(-1, Math.subtractExact(0, 1))
    assertEquals(0, Math.subtractExact(1, 1))
    assertEquals(1, Math.subtractExact(0, -1))
    assertEquals(-1, Math.subtractExact(-1, 0))
    assertEquals(0, Math.subtractExact(-1, -1))
    assertEquals(Int.MinValue, Math.subtractExact(Int.MinValue, 0))
    assertEquals(Int.MaxValue, Math.subtractExact(Int.MaxValue, 0))
    assertEquals(-2147483647, Math.subtractExact(Int.MinValue, -1))
    assertEquals(2147483646, Math.subtractExact(Int.MaxValue, 1))
    assertEquals(Int.MinValue, Math.subtractExact(-1, Int.MaxValue))
    assertEquals(Int.MaxValue, Math.subtractExact(0, -Int.MaxValue))
    assertEquals(-2147483647, Math.subtractExact(0, Int.MaxValue))
    assertEquals(Int.MaxValue, Math.subtractExact(-1, Int.MinValue))
    assertEquals(Int.MinValue, Math.subtractExact(-1073741824, 1073741824))
    assertThrows(classOf[ArithmeticException], Math.subtractExact(0, Int.MinValue))
    assertThrows(classOf[ArithmeticException], Math.subtractExact(Int.MinValue, 1))
    assertThrows(classOf[ArithmeticException], Math.subtractExact(Int.MinValue, Int.MaxValue))
    assertThrows(classOf[ArithmeticException], Math.subtractExact(-2, Int.MaxValue))
    assertThrows(classOf[ArithmeticException], Math.subtractExact(Int.MaxValue, -1))
    assertThrows(classOf[ArithmeticException], Math.subtractExact(Int.MaxValue, Int.MinValue))
    assertThrows(classOf[ArithmeticException], Math.subtractExact(1073741824, -1073741824))

    assertEquals(0L, Math.subtractExact(0L, 0L))
    assertEquals(1L, Math.subtractExact(1L, 0L))
    assertEquals(-1L, Math.subtractExact(0L, 1L))
    assertEquals(0L, Math.subtractExact(1L, 1L))
    assertEquals(1L, Math.subtractExact(0L, -1L))
    assertEquals(-1L, Math.subtractExact(-1L, 0L))
    assertEquals(0L, Math.subtractExact(-1L, -1L))
    assertEquals(Long.MinValue, Math.subtractExact(Long.MinValue, 0))
    assertEquals(Long.MaxValue, Math.subtractExact(Long.MaxValue, 0))
    assertEquals(-9223372036854775807L, Math.subtractExact(Long.MinValue, -1))
    assertEquals(9223372036854775806L, Math.subtractExact(Long.MaxValue, 1))
    assertEquals(Long.MinValue, Math.subtractExact(-1, Long.MaxValue))
    assertEquals(Long.MaxValue, Math.subtractExact(0, -Long.MaxValue))
    assertEquals(-9223372036854775807L, Math.subtractExact(0, Long.MaxValue))
    assertEquals(Long.MaxValue, Math.subtractExact(-1, Long.MinValue))
    assertEquals(Long.MinValue, Math.subtractExact(-4611686018427387904L, 4611686018427387904L))

    assertThrows(classOf[ArithmeticException], Math.subtractExact(0, Long.MinValue))
    assertThrows(classOf[ArithmeticException], Math.subtractExact(Long.MinValue, 1))
    assertThrows(classOf[ArithmeticException], Math.subtractExact(Long.MinValue, Long.MaxValue))
    assertThrows(classOf[ArithmeticException], Math.subtractExact(Long.MinValue, 1))
    assertThrows(classOf[ArithmeticException], Math.subtractExact(-2, Long.MaxValue))
    assertThrows(classOf[ArithmeticException], Math.subtractExact(Long.MaxValue, -1))
    assertThrows(classOf[ArithmeticException], Math.subtractExact(Long.MaxValue, Long.MinValue))
    assertThrows(
        classOf[ArithmeticException], Math.subtractExact(4611686018427387904L, -4611686018427387904L))
  }

  @Test def multiplyExactIntInt(): Unit = {
    for (n <- Seq(Int.MinValue, -1, 0, 1, Int.MaxValue)) {
      assertEquals(0, Math.multiplyExact(n, 0))
      assertEquals(0, Math.multiplyExact(0, n))
      assertEquals(n, Math.multiplyExact(n, 1))
      assertEquals(n, Math.multiplyExact(1, n))
    }
    assertEquals(Int.MaxValue, Math.multiplyExact(-2147483647, -1))
    assertEquals(Int.MaxValue, Math.multiplyExact(-1, -2147483647))
    assertEquals(2147483646, Math.multiplyExact(1073741823, 2))
    assertEquals(2147483646, Math.multiplyExact(2, 1073741823))
    assertEquals(Int.MinValue, Math.multiplyExact(1073741824, -2))
    assertEquals(Int.MinValue, Math.multiplyExact(-2, 1073741824))

    assertThrows(classOf[ArithmeticException], Math.multiplyExact(Int.MinValue, -1))
    assertThrows(classOf[ArithmeticException], Math.multiplyExact(-1, Int.MinValue))
    assertThrows(classOf[ArithmeticException], Math.multiplyExact(Int.MinValue, Int.MinValue))
    assertThrows(classOf[ArithmeticException], Math.multiplyExact(Int.MaxValue, Int.MaxValue))
    assertThrows(classOf[ArithmeticException], Math.multiplyExact(Int.MinValue, Int.MaxValue))
    assertThrows(classOf[ArithmeticException], Math.multiplyExact(Int.MaxValue, Int.MinValue))
    assertThrows(classOf[ArithmeticException], Math.multiplyExact(1073741824, 2))
    assertThrows(classOf[ArithmeticException], Math.multiplyExact(2, 1073741824))
    assertThrows(classOf[ArithmeticException], Math.multiplyExact(1073741825, -2))
    assertThrows(classOf[ArithmeticException], Math.multiplyExact(-2, 1073741825))
  }

  @Test def multiplyExactLongLong(): Unit = {
    for (n <- Seq(Long.MinValue, -1L, 0L, 1L, Long.MaxValue)) {
      assertEquals(0L, Math.multiplyExact(n, 0L))
      assertEquals(0L, Math.multiplyExact(0L, n))
      assertEquals(n, Math.multiplyExact(n, 1L))
      assertEquals(n, Math.multiplyExact(1L, n))
    }
    assertEquals(0L, Math.multiplyExact(Long.MinValue, 0L))
    assertEquals(0L, Math.multiplyExact(0L, Long.MinValue))
    assertEquals(Long.MaxValue, Math.multiplyExact(-9223372036854775807L, -1L))
    assertEquals(Long.MaxValue, Math.multiplyExact(-1L, -9223372036854775807L))
    assertEquals(9223372036854775806L, Math.multiplyExact(4611686018427387903L, 2L))
    assertEquals(9223372036854775806L, Math.multiplyExact(2L, 4611686018427387903L))
    assertEquals(Long.MinValue, Math.multiplyExact(4611686018427387904L, -2L))
    assertEquals(Long.MinValue, Math.multiplyExact(-2L, 4611686018427387904L))

    assertThrows(classOf[ArithmeticException], Math.multiplyExact(Long.MinValue, -1L))
    assertThrows(classOf[ArithmeticException], Math.multiplyExact(-1L, Long.MinValue))
    assertThrows(classOf[ArithmeticException], Math.multiplyExact(Long.MinValue, Long.MinValue))
    assertThrows(classOf[ArithmeticException], Math.multiplyExact(Long.MaxValue, Long.MaxValue))
    assertThrows(classOf[ArithmeticException], Math.multiplyExact(Long.MinValue, Long.MaxValue))
    assertThrows(classOf[ArithmeticException], Math.multiplyExact(Long.MaxValue, Long.MinValue))
    assertThrows(classOf[ArithmeticException], Math.multiplyExact(4611686018427387904L, 2L))
    assertThrows(classOf[ArithmeticException], Math.multiplyExact(2L, 4611686018427387904L))
    assertThrows(classOf[ArithmeticException], Math.multiplyExact(4611686018427387905L, -2L))
    assertThrows(classOf[ArithmeticException], Math.multiplyExact(-2L, 4611686018427387905L))
  }

  @Test def multiplyExactLongInt(): Unit = {
    for (n <- Seq(Long.MinValue, -1L, 0L, 1L, Long.MaxValue)) {
      assertEquals(0L, Math.multiplyExact(n, 0))
      assertEquals(n, Math.multiplyExact(n, 1))
    }
    for (n <- Seq(Int.MinValue, -1, 0, 1, Int.MaxValue)) {
      assertEquals(0L, Math.multiplyExact(0L, n))
      assertEquals(n.toLong, Math.multiplyExact(1L, n))
    }
    assertEquals(Long.MaxValue, Math.multiplyExact(-9223372036854775807L, -1))
    assertEquals(2147483648L, Math.multiplyExact(-1L, Int.MinValue))
    assertEquals(31284307708346368L, Math.multiplyExact(-14567891L, Int.MinValue))
    assertEquals(9223372036854775806L, Math.multiplyExact(4611686018427387903L, 2))
    assertEquals(922337202L, Math.multiplyExact(2L, 461168601))
    assertEquals(Long.MinValue, Math.multiplyExact(4611686018427387904L, -2))
    assertEquals(-4294967294L, Math.multiplyExact(-2L, Int.MaxValue))
    assertEquals(-6415938107894138L, Math.multiplyExact(-2987654L, Int.MaxValue))

    assertThrows(classOf[ArithmeticException], Math.multiplyExact(Long.MinValue, -1))
    assertThrows(classOf[ArithmeticException], Math.multiplyExact(-12345678910L, Int.MinValue))
    assertThrows(classOf[ArithmeticException], Math.multiplyExact(Long.MinValue, Int.MinValue))
    assertThrows(classOf[ArithmeticException], Math.multiplyExact(Long.MaxValue, Int.MaxValue))
    assertThrows(classOf[ArithmeticException], Math.multiplyExact(Long.MinValue, Int.MaxValue))
    assertThrows(classOf[ArithmeticException], Math.multiplyExact(Long.MaxValue, Int.MinValue))
    assertThrows(classOf[ArithmeticException], Math.multiplyExact(4611686018427387904L, 2))
    assertThrows(classOf[ArithmeticException], Math.multiplyExact(29876541321L, 461168601))
    assertThrows(classOf[ArithmeticException], Math.multiplyExact(4611686018427387905L, -2))
    assertThrows(classOf[ArithmeticException], Math.multiplyExact(-29876541321L, 461168601))
  }

  @Test def incrementExact(): Unit = {
    assertEquals(Int.MaxValue, Math.incrementExact(Int.MaxValue - 1))
    assertEquals(Long.MaxValue, Math.incrementExact(Long.MaxValue - 1))

    assertThrows(classOf[ArithmeticException], Math.incrementExact(Int.MaxValue))
    assertThrows(classOf[ArithmeticException], Math.incrementExact(Long.MaxValue))
  }

  @Test def decrementExact(): Unit = {
    assertEquals(Int.MinValue, Math.decrementExact(Int.MinValue + 1))
    assertEquals(Long.MinValue, Math.decrementExact(Long.MinValue + 1))

    assertThrows(classOf[ArithmeticException], Math.decrementExact(Int.MinValue))
    assertThrows(classOf[ArithmeticException], Math.decrementExact(Long.MinValue))
  }

  @Test def negateExact(): Unit = {
    assertEquals(Int.MaxValue, Math.negateExact(Int.MinValue + 1))
    assertEquals(Int.MinValue + 1, Math.negateExact(Int.MaxValue))
    assertEquals(Long.MaxValue, Math.negateExact(Long.MinValue + 1))
    assertEquals(Long.MinValue + 1, Math.negateExact(Long.MaxValue))

    assertThrows(classOf[ArithmeticException], Math.negateExact(Int.MinValue))
    assertThrows(classOf[ArithmeticException], Math.negateExact(Long.MinValue))
  }

  @Test def toIntExact(): Unit = {
    assertEquals(Int.MinValue, Math.toIntExact(-2147483648L))
    assertEquals(Int.MaxValue, Math.toIntExact(2147483647L))

    assertThrows(classOf[ArithmeticException], Math.toIntExact(-2147483649L))
    assertThrows(classOf[ArithmeticException], Math.toIntExact(2147483648L))
  }

  @Test def testMultiplyFull(): Unit = {
    @inline def test(expected: Long, x: Int, y: Int): Unit = {
      assertEquals(expected, Math.multiplyFull(x, y))
      assertEquals(expected, Math.multiplyFull(x, hideFromOptimizer(y)))
      assertEquals(expected, Math.multiplyFull(hideFromOptimizer(x), y))
      assertEquals(expected, Math.multiplyFull(hideFromOptimizer(x), hideFromOptimizer(y)))
    }

    test(2641928036408725662L, 1942041231, 1360387202)
    test(54843908448922272L, 1565939409, 35023008)
    test(510471553407128558L, 1283300489, 397780222)
    test(-1211162085735907941L, -1990140693, 608581137)
    test(-1197265696701533712L, -584098468, 2049766884)
    test(203152587796496856L, -1809591416, -112264341)
    test(-1869763755321108598L, 1235591906, -1513253483)
    test(-737954189546644064L, 675415792, -1092592442)
    test(-2570904460570261986L, 1639253754, -1568338309)
    test(1106623967126000400L, 2088029790, 529984760)
    test(1407516248272451352L, -869881054, -1618055988)
    test(-2120367337662071940L, -1558894530, 1360173698)
    test(-1464086284066637244L, -1417313902, 1033000722)
    test(36729253163312334L, -1673852034, -21942951)
    test(-3197007331876781046L, 1876799847, -1703435418)
    test(461794994386945009L, -246001091, -1877207099)
    test(-1206231192496917804L, 867896526, -1389832954)
    test(-1739671893103255929L, -1083992841, 1604873969)
    test(-409626127116780624L, 240101424, -1706054551)
    test(-3083566560548370936L, -1568530113, 1965895672)
    test(-1205028798380605000L, -1201743532, 1002733750)
    test(-1328689065035027168L, 929349664, -1429697687)
    test(-124212693522020684L, 80893862, -1535502082)
    test(-82341860111074830L, -243230690, 338534007)
    test(-846837059701860202L, 1959770926, -432110227)
    test(335728245390354432L, 506816728, 662425344)
    test(745294755971022170L, 1521993302, 489683335)
    test(-2370525755201631608L, 2023520366, -1171485988)
    test(-1039854583047715776L, 593162592, -1753068378)
    test(-152985384388127808L, -635946432, 240563319)
    test(-678107568956539050L, 649113254, -1044667575)
    test(-3064094283703186444L, -1890896836, 1620444979)
    test(1240687269228318870L, -1080325230, -1148438669)
    test(-46551523496333580L, 27167878, -1713476610)
    test(-2500430606368427103L, 2023288183, -1235825241)
    test(92963399778762084L, 896198732, 103730787)
    test(2469065794894324667L, 2105111101, 1172890967)
    test(172558569988357136L, -142945148, -1207166332)
    test(335684786634110970L, -1647598405, -203741874)
    test(2406859843746696240L, 2049365815, 1174441296)
    test(3100973294006114952L, 1991928152, 1556769651)
    test(-335912134649077352L, 866240524, -387781598)
    test(84303320581066207L, 75666091, 1114149277)
    test(-2623126349572207976L, 1426933667, -1838295928)
    test(59139945163750590L, 149344270, 395997417)
    test(-105764175098643999L, 68726447, -1538915217)
    test(8595303129864000L, 726092025, 11837760)
    test(-2958527843471399088L, 1536412078, -1925608296)
    test(1532625839159904477L, 867021537, 1767690621)
    test(384402376484481316L, 1207235521, 318415396)
    test(-219376614576542698L, 1816299166, -120782203)
    test(-672138807810988440L, 531516745, -1264567512)
    test(-193351903065245331L, 170858169, -1131651499)
    test(71263251057597648L, 51058196, 1395725988)
    test(-774312974742971385L, 1958551603, -395349795)
    test(-1846593638370672048L, 1190143097, -1551572784)
    test(240083094242536384L, 1404614968, 170924488)
    test(-130950827889833280L, -115480554, 1133964320)
    test(128954457719585228L, 735993884, 175211317)
    test(364779990580792000L, -668489125, -545678272)
    test(107252402494512045L, 759517757, 141211185)
    test(3038084150893069044L, -1924640913, -1578519988)
    test(760804294233336624L, -728394552, -1044494762)
    test(1171051779605774913L, 848233701, 1380576813)
    test(-1805862307837393080L, -1385644986, 1303264780)
    test(172227703288618734L, -104999826, -1640266559)
    test(150448013961014407L, 163398103, 920745169)
    test(-671469201380991232L, 650262784, -1032612073)
    test(-1325861126942924945L, -1773644581, 747534845)
    test(987406376890116568L, -1626507773, -607071416)
    test(2918138947401192144L, 1695881208, 1720721318)
    test(-2590993826910153940L, -1397240042, 1854365570)
    test(954644624447419276L, -1516139806, -629654746)
    test(407510452326678620L, -384747652, -1059162935)
    test(149866317537821404L, 1530355444, 97929091)
    test(922044716091910632L, 968149268, 952378674)
    test(-3508732521573808284L, 1825364562, -1922209182)
    test(1701723136959404304L, 894776752, 1901841027)
    test(-2435876799625512705L, -1276062909, 1908900245)
    test(-516933170985379201L, 657063047, -786732983)
    test(123334479976750576L, 313765817, 393078128)
    test(-1072624004420456775L, -894199299, 1199535725)
    test(301682711612188737L, 330918981, 911651277)
    test(1790992996470651507L, -1115945231, -1604911197)
    test(-2750453268538140155L, 1878389719, -1464261245)
    test(758285757353272504L, 1259684942, 601964612)
    test(-218581674312137400L, -161533394, 1353167100)
    test(-1824007072461951836L, -1244277844, 1465916219)
    test(-92753167730460334L, -65368843, 1418920138)
    test(-2326636630979491248L, 1124395877, -2069232624)
    test(-7380586257943446L, 29715454, -248375349)
    test(31319707234597638L, 491995506, 63658523)
    test(-1196559502630778250L, -1752963990, 682592175)
    test(166065559841839548L, -911521074, -182185102)
    test(-1222260378510810100L, 1071539812, -1140657925)
    test(57800571165871464L, -257569032, -224408077)
    test(332444627169725608L, 1247224172, 266547614)
    test(217903869180130650L, 1069161915, 203808110)
    test(920425054266935850L, -901689546, -1020778225)
    test(-507632632656614388L, 864632142, -587108214)
  }

  @Test def testMultiplyHigh(): Unit = {
    def test(expected: Long, x: Long, y: Long): Unit =
      assertEquals(expected, Math.multiplyHigh(x, y))

    test(-2514789262281153376L, 8217931296694472096L, -5644933286224084859L)
    test(-298247406641127011L, -8034902747807161194L, 684724352445702293L)
    test(242644198957550459L, 717019025263929004L, 6242505821226454837L)
    test(-1089698470915011537L, -7558081430876177893L, 2659588811568490384L)
    test(138675986327040026L, 2362930226177876193L, 1082605148727562445L)
    test(-1260260349245855816L, -3350308785473442797L, 6938972380570262589L)
    test(-1799534229489533301L, -4097805274432763180L, 8100811327075225922L)
    test(437623091041087696L, -2968271773754119013L, -2719670493975918294L)
    test(-107841114219899514L, 2013609532543228156L, -987936043452088475L)
    test(2757621741022067854L, -7005993850636185311L, -7260803191272031988L)
    test(-187671345159116030L, 1781219534362173574L, -1943570237881252419L)
    test(-515018730942796014L, 6085558843030314089L, -1561141543105626636L)
    test(-119091959391883575L, 7423442237814967910L, -295935339127164155L)
    test(18351865713513547L, -1886460125362775846L, -179453657960126825L)
    test(3928100041033091765L, 8449838094261471293L, 8575389888485029447L)
    test(-7404756889594137L, -89549316594063561L, 1525345591296625693L)
    test(714591873345926311L, -2929853068304815970L, -4499165349746322236L)
    test(1305977852854305585L, -5568549492657237090L, -4326268312655360053L)
    test(-2435010516398991446L, 6443930667478151719L, -6970592660082469124L)
    test(2031324595328562735L, 5390460907312723801L, 6951413911530987604L)
    test(34713245667458599L, -535353692461820541L, -1196118319182197181L)
    test(255381044848343425L, -3176530727082196631L, -1483048388428836603L)
    test(6566871520624982L, -33326351213089011L, -3634883324950494373L)
    test(156130078476475485L, 687410849583778615L, 4189767446364284457L)
    test(1647679448547038188L, 4460502251200507739L, 6814102850116870938L)
    test(-2241611115434343963L, 5633894511267143863L, -7339581257068946568L)
    test(-93572860194426351L, -1075368508503119813L, 1605137764964203383L)
    test(1663347345126188661L, -6330756750592024018L, -4846710115399342760L)
    test(-1686630202076061136L, 5124142056960069542L, -6071813649745693328L)
    test(728105493712673843L, -8079843401135830331L, -1662306437683128283L)
    test(-2030727779883712688L, 4452689522888653156L, -8412963770845872378L)
    test(734253555387491804L, 5835084770836409518L, 2321232330529258387L)
    test(2018627311798804222L, -7211950082779933827L, -5163250018863045382L)
    test(-1244560006523295051L, -7326211205612788508L, 3133690700470219958L)
    test(-492070935033321215L, 1614944457187625808L, -5620692751550184667L)
    test(319340972880203566L, 2310036532484690677L, 2550090059672932009L)
    test(1766280783448332865L, 5949345770128658249L, 5476590340096838859L)
    test(2757208297958468913L, -5707089944199929572L, -8911987777945981523L)
    test(408328069441815717L, 1242541635079749093L, 6062028975489127199L)
    test(-77985829287979398L, -7943526433115400350L, 181101510313367840L)
    test(-230121117022373017L, -780391911062895469L, 5439555807140802418L)
    test(2588662639521587653L, 7451684432618227097L, 6408268846625040081L)
    test(861249002493118404L, 1744344496585548181L, 9107856827493957233L)
    test(-2703044944335540474L, 8052570526613861366L, -6192106997771248181L)
    test(-2975059248415970510L, 6503508572335523474L, -8438546047759521035L)
    test(-370291189062632935L, -8722964233277178137L, 783067156383574516L)
    test(-90473002639507852L, 852694261922564555L, -1957245873225555126L)
    test(-218977334338454381L, -1819563432425194345L, 2219993418476586419L)
    test(-1087231185918604076L, -2941838679159182506L, 6817462690146034563L)
    test(-1170480051005916145L, -2771463765488827700L, 7790665067735548924L)
    test(-371145713487913188L, 3224241917397787909L, -2123423169279885562L)
    test(-502492608136209963L, 1568228348895174267L, -5910716094215359887L)
    test(1445926343733049503L, -7706328512722939071L, -3461133686196008644L)
    test(-1374053009197983052L, -8787832166727089323L, 2884306814637966447L)
    test(-1910150305525172307L, 8663815092401732543L, -4067036686787486282L)
    test(2074971709256543740L, 8092193156887080609L, 4730049238662438083L)
    test(953725989108917020L, 8492699833366153401L, 2071560232049848145L)
    test(334989155711573307L, 1093268576921704206L, 5652279186765632978L)
    test(129011196343964709L, 1000276763122669782L, 2379178052852915387L)
    test(239042793587178901L, 3208737625070847213L, 1374235525371105170L)
    test(127809344420152430L, -7696730067895344868L, -306320508313194466L)
    test(-2506455997163955037L, -5731747797284935902L, 8066641092198683254L)
    test(3016086034985660469L, -6992699346126002928L, -7956436339922591224L)
    test(-1527917483534567268L, -8938885845855254814L, 3153089016969294968L)
    test(-1268939936756528050L, 5537112727075101653L, -4227439716695399205L)
    test(-37535014067603004L, -8605247800544091240L, 80462389271855887L)
    test(-2710920384572235679L, -7926242046619125682L, 6309125338878172023L)
    test(-3331830886924716794L, 6823617049086893513L, -9007163096323738999L)
    test(1854911433578401793L, -4644835313936852982L, -7366693150982113934L)
    test(-3840461794042836575L, 8006480391435326631L, -8848334396141248546L)
    test(-1212641710132993432L, -7017377545321262459L, 3187699555205380404L)
    test(946047090630044138L, -5829622550331878687L, -2993588077419595837L)
    test(3518955178043574292L, -7909090733489625033L, -8207424565425867851L)
    test(1231895337081111773L, 2841977238766797132L, 7996002817598962425L)
    test(-1649686524869089287L, -3558405071306300052L, 8551962049372852642L)
    test(1156466789444347220L, -8077807627762096372L, -2640945152160624636L)
    test(-284428196958678125L, 7604654143237097972L, -689942508603024688L)
    test(24530734973246035L, -4976536915346383672L, -90929133590073966L)
    test(915668791878818L, -4915702564252847L, -3436153355352311231L)
    test(-59487608720960501L, 2234272329433906652L, -491145452224512365L)
    test(-935777346233643464L, 2234022931260640741L, -7726888105936443458L)
    test(-539196324963981948L, 1233384294780865907L, -8064328899098291942L)
    test(-302740552339519239L, 1652272762436229815L, -3379936785683182277L)
    test(-1602328337662720444L, -5891195966699023422L, 5017273391344774367L)
    test(1971437877011804292L, 6123334000940359947L, 5939021122948580484L)
    test(3518273874050862283L, -7935043146462869940L, -8178997459486413381L)
    test(989386049294028022L, 3631504400505165814L, 5025727419987895939L)
    test(1075600553777136761L, 8162668046881939535L, 2430740540606242760L)
    test(555876997051543592L, -1422006546765159905L, -7211022146415941068L)
    test(1442987791832810570L, 3172003226122803882L, 8391676993961733131L)
    test(122174343239443206L, 592078109511582332L, 3806455273225175653L)
    test(-555975358284841098L, -2610695041141095892L, 3928430928909536969L)
    test(1217820260754824228L, -2566343358431797989L, -8753629401971345682L)
    test(-843540703271762806L, 2010390971620435041L, -7740076278033066915L)
    test(28227414827282063L, 1691814723551530731L, 307778322255183098L)
    test(-3487482743675782331L, 8885183126228404590L, -7240447464066348779L)
    test(-641218088086423374L, -5793475349478143447L, 2041673650588512538L)
    test(491218135799199820L, -3483174304311045377L, -2601470510458659970L)
    test(-61083956648009538L, -331097881159246733L, 3403223576515274855L)
    test(-1760654512150512675L, -6642702867806073297L, 4889326503714183951L)
  }

  @Test def floorDiv(): Unit = {
    assertEquals(0, Math.floorDiv(0, 1))
    assertEquals(0, Math.floorDiv(0, -1))
    assertEquals(1, Math.floorDiv(1, 1))
    assertEquals(-1, Math.floorDiv(1, -1))
    assertEquals(0, Math.floorDiv(1, 2))
    assertEquals(-1, Math.floorDiv(1, -2))
    assertEquals(-1, Math.floorDiv(-1, 2))
    assertEquals(0, Math.floorDiv(-1, -2))
    assertEquals(0, Math.floorDiv(1, Int.MaxValue))
    assertEquals(-1, Math.floorDiv(1, Int.MinValue))
    assertEquals(-1, Math.floorDiv(-1, Int.MaxValue))
    assertEquals(0, Math.floorDiv(-1, Int.MinValue))
    assertEquals(Int.MaxValue, Math.floorDiv(Int.MaxValue, 1))
    assertEquals(-Int.MaxValue, Math.floorDiv(Int.MaxValue, -1))
    assertEquals(Int.MinValue, Math.floorDiv(Int.MinValue, 1))
    assertEquals(Int.MinValue, Math.floorDiv(Int.MinValue, -1))

    assertThrows(classOf[ArithmeticException], Math.floorDiv(5, 0))

    assertEquals(0L, Math.floorDiv(0L, 1L))
    assertEquals(0L, Math.floorDiv(0L, -1L))
    assertEquals(1L, Math.floorDiv(1L, 1L))
    assertEquals(-1L, Math.floorDiv(1L, -1L))
    assertEquals(0L, Math.floorDiv(1L, 2L))
    assertEquals(-1L, Math.floorDiv(1L, -2L))
    assertEquals(-1L, Math.floorDiv(-1L, 2L))
    assertEquals(0L, Math.floorDiv(-1L, -2L))
    assertEquals(0L, Math.floorDiv(1L, Long.MaxValue))
    assertEquals(-1L, Math.floorDiv(1L, Long.MinValue))
    assertEquals(-1L, Math.floorDiv(-1L, Long.MaxValue))
    assertEquals(0L, Math.floorDiv(-1L, Long.MinValue))
    assertEquals(Long.MaxValue, Math.floorDiv(Long.MaxValue, 1))
    assertEquals(-Long.MaxValue, Math.floorDiv(Long.MaxValue, -1))
    assertEquals(Long.MinValue, Math.floorDiv(Long.MinValue, 1))
    assertEquals(Long.MinValue, Math.floorDiv(Long.MinValue, -1))

    assertThrows(classOf[ArithmeticException], Math.floorDiv(5L, 0L))
  }

  @Test def floorMod(): Unit = {
    assertEquals(0, Math.floorMod(0, 1))
    assertEquals(0, Math.floorMod(0, -1))
    assertEquals(0, Math.floorMod(1, 1))
    assertEquals(0, Math.floorMod(1, -1))
    assertEquals(1, Math.floorMod(1, 3))
    assertEquals(-2, Math.floorMod(1, -3))
    assertEquals(2, Math.floorMod(-1, 3))
    assertEquals(-1, Math.floorMod(-1, -3))
    assertEquals(1, Math.floorMod(1, Int.MaxValue))
    assertEquals(-2147483647, Math.floorMod(1, Int.MinValue))
    assertEquals(2147483646, Math.floorMod(-1, Int.MaxValue))
    assertEquals(-1, Math.floorMod(-1, Int.MinValue))
    assertEquals(0, Math.floorMod(Int.MaxValue, 1))
    assertEquals(0, Math.floorMod(Int.MaxValue, -1))
    assertEquals(0, Math.floorMod(Int.MinValue, 1))
    assertEquals(0, Math.floorMod(Int.MinValue, -1))

    assertThrows(classOf[ArithmeticException], Math.floorMod(5, 0))

    assertEquals(0L, Math.floorMod(0L, 1L))
    assertEquals(0L, Math.floorMod(0L, -1L))
    assertEquals(0L, Math.floorMod(1L, 1L))
    assertEquals(0L, Math.floorMod(1L, -1L))
    assertEquals(1L, Math.floorMod(1L, 3L))
    assertEquals(-2L, Math.floorMod(1L, -3L))
    assertEquals(2L, Math.floorMod(-1L, 3L))
    assertEquals(-1L, Math.floorMod(-1L, -3L))
    assertEquals(1L, Math.floorMod(1L, Long.MaxValue))
    assertEquals(-9223372036854775807L, Math.floorMod(1L, Long.MinValue))
    assertEquals(9223372036854775806L, Math.floorMod(-1L, Long.MaxValue))
    assertEquals(-1L, Math.floorMod(-1, Long.MinValue))
    assertEquals(0L, Math.floorMod(Long.MaxValue, 1L))
    assertEquals(0L, Math.floorMod(Long.MaxValue, -1L))
    assertEquals(0L, Math.floorMod(Long.MinValue, 1L))
    assertEquals(0L, Math.floorMod(Long.MinValue, -1L))

    assertThrows(classOf[ArithmeticException], Math.floorMod(5L, 0L))
  }

  @Test def nextDownForDouble(): Unit = {
    // Specials
    assertSameDouble(-Double.MinPositiveValue, Math.nextDown(0.0))
    assertSameDouble(-Double.MinPositiveValue, Math.nextDown(-0.0))
    assertSameDouble(Double.MaxValue, Math.nextDown(Double.PositiveInfinity))
    assertSameDouble(Double.NegativeInfinity, Math.nextDown(Double.NegativeInfinity))
    assertSameDouble(Double.NaN, Math.nextDown(Double.NaN))

    // Corner cases
    val MinNormal = java.lang.Double.MIN_NORMAL
    val MaxSubnormal = 2.225073858507201e-308
    assertSameDouble(1.7976931348623155e+308, Math.nextDown(Double.MaxValue))
    assertSameDouble(Double.NegativeInfinity, Math.nextDown(Double.MinValue))
    assertSameDouble(0.0, Math.nextDown(Double.MinPositiveValue))
    assertSameDouble(MaxSubnormal, Math.nextDown(MinNormal))
    assertSameDouble(-MinNormal, Math.nextDown(-MaxSubnormal))

    // Try very hard to produce non-canonical NaN's that are corner cases
    @noinline def fromBits(bits: Long): Double = java.lang.Double.longBitsToDouble(bits)

    for (bits <- List(Long.MaxValue, -1L, 0x7ff0000000000001L, 0xfff0000000000001L))
      assertSameDouble(Double.NaN, Math.nextDown(fromBits(bits)))

    // Random values
    assertSameDouble(9007199254740991.0, Math.nextDown(9007199254740992.0))
    assertSameDouble(9007199254740992.0, Math.nextDown(9007199254740994.0))
    assertSameDouble(0.9999999999999999, Math.nextDown(1.0))
  }

  @Test def nextDownForFloat(): Unit = {
    // Specials
    assertSameFloat(-Float.MinPositiveValue, Math.nextDown(0.0f))
    assertSameFloat(-Float.MinPositiveValue, Math.nextDown(-0.0f))
    assertSameFloat(Float.MaxValue, Math.nextDown(Float.PositiveInfinity))
    assertSameFloat(Float.NegativeInfinity, Math.nextDown(Float.NegativeInfinity))
    assertSameFloat(Float.NaN, Math.nextDown(Float.NaN))

    // Corner cases
    val MinNormal = java.lang.Float.MIN_NORMAL
    val MaxSubnormal = 1.1754942e-38f
    assertSameFloat(3.4028233e38f, Math.nextDown(Float.MaxValue))
    assertSameFloat(Float.NegativeInfinity, Math.nextDown(Float.MinValue))
    assertSameFloat(0.0f, Math.nextDown(Float.MinPositiveValue))
    assertSameFloat(MaxSubnormal, Math.nextDown(MinNormal))
    assertSameFloat(-MinNormal, Math.nextDown(-MaxSubnormal))

    // Try very hard to produce non-canonical NaN's that are corner cases
    @noinline def fromBits(bits: Int): Float = java.lang.Float.intBitsToFloat(bits)

    for (bits <- List(Int.MaxValue, -1, 0x7f800001, 0xff800001))
      assertSameFloat(Float.NaN, Math.nextDown(fromBits(bits)))

    // Random values
    assertSameFloat(9007198700000000.0f, Math.nextDown(9007199300000000.0f))
    assertSameFloat(0.99999994f, Math.nextDown(1.0f))
  }

  @Test def scalbDouble(): Unit = {
    import java.lang.Double.{MIN_NORMAL => MinNormal}
    import Double.{PositiveInfinity, NegativeInfinity, MinPositiveValue, MaxValue, NaN}

    // Specials
    for {
      special <- List(+0.0, -0.0, PositiveInfinity, NegativeInfinity, NaN)
      scaleFactor <- List(0, 1, -1, 50, -50, 10000, -10000, Int.MinValue, Int.MaxValue)
    } {
      assertSameDouble(s"scalb($special, $scaleFactor)", special, Math.scalb(special, scaleFactor))
    }

    // Normal-to-normal
    assertSameDouble(10.5, Math.scalb(5.25, 1))
    assertSameDouble(-10.5, Math.scalb(-5.25, 1))
    assertSameDouble(5.25, Math.scalb(10.5, -1))
    assertSameDouble(20.0 * MinNormal, Math.scalb(5.0 * MinNormal, 2))
    assertSameDouble(5.0 * MinNormal, Math.scalb(20.0 * MinNormal, -2))

    // Subnormal-to-subnormal
    assertSameDouble(20 * MinPositiveValue, Math.scalb(5 * MinPositiveValue, 2))
    assertSameDouble(-20 * MinPositiveValue, Math.scalb(-5 * MinPositiveValue, 2))
    assertSameDouble(5 * MinPositiveValue, Math.scalb(20 * MinPositiveValue, -2))

    // Subnormal-to-subnormal with rounding
    assertSameDouble(6 * MinPositiveValue, Math.scalb(25 * MinPositiveValue, -2))
    assertSameDouble(6 * MinPositiveValue, Math.scalb(26 * MinPositiveValue, -2)) // even down
    assertSameDouble(7 * MinPositiveValue, Math.scalb(27 * MinPositiveValue, -2))
    assertSameDouble(7 * MinPositiveValue, Math.scalb(28 * MinPositiveValue, -2)) // exact
    assertSameDouble(7 * MinPositiveValue, Math.scalb(29 * MinPositiveValue, -2))
    assertSameDouble(8 * MinPositiveValue, Math.scalb(30 * MinPositiveValue, -2)) // even up
    assertSameDouble(8 * MinPositiveValue, Math.scalb(31 * MinPositiveValue, -2))
    assertSameDouble(-6 * MinPositiveValue, Math.scalb(-25 * MinPositiveValue, -2))
    assertSameDouble(-6 * MinPositiveValue, Math.scalb(-26 * MinPositiveValue, -2)) // even up
    assertSameDouble(-7 * MinPositiveValue, Math.scalb(-27 * MinPositiveValue, -2))
    assertSameDouble(-7 * MinPositiveValue, Math.scalb(-28 * MinPositiveValue, -2)) // exact
    assertSameDouble(-7 * MinPositiveValue, Math.scalb(-29 * MinPositiveValue, -2))
    assertSameDouble(-8 * MinPositiveValue, Math.scalb(-30 * MinPositiveValue, -2)) // even down
    assertSameDouble(-8 * MinPositiveValue, Math.scalb(-31 * MinPositiveValue, -2))

    // Subnormal-to-normal
    assertSameDouble(40 * MinNormal, Math.scalb(0.625 * MinNormal, 6))
    assertSameDouble(2.5 * MinNormal, Math.scalb(0.625 * MinNormal, 2))
    assertSameDouble(-40 * MinNormal, Math.scalb(-0.625 * MinNormal, 6))
    assertSameDouble(-2.5 * MinNormal, Math.scalb(-0.625 * MinNormal, 2))

    // Normal-to-subnormal
    assertSameDouble(0.625 * MinNormal, Math.scalb(40 * MinNormal, -6))
    assertSameDouble(0.625 * MinNormal, Math.scalb(2.5 * MinNormal, -2))
    assertSameDouble(-0.625 * MinNormal, Math.scalb(-40 * MinNormal, -6))
    assertSameDouble(-0.625 * MinNormal, Math.scalb(-2.5 * MinNormal, -2))

    // Normal-to-subnormal with rounding
    assertSameDouble(6 * MinPositiveValue, Math.scalb(25 * MinNormal, -54))
    assertSameDouble(6 * MinPositiveValue, Math.scalb(26 * MinNormal, -54)) // even down
    assertSameDouble(7 * MinPositiveValue, Math.scalb(27 * MinNormal, -54))
    assertSameDouble(7 * MinPositiveValue, Math.scalb(28 * MinNormal, -54)) // exact
    assertSameDouble(7 * MinPositiveValue, Math.scalb(29 * MinNormal, -54))
    assertSameDouble(8 * MinPositiveValue, Math.scalb(30 * MinNormal, -54)) // even up
    assertSameDouble(8 * MinPositiveValue, Math.scalb(31 * MinNormal, -54))
    assertSameDouble(-6 * MinPositiveValue, Math.scalb(-25 * MinNormal, -54))
    assertSameDouble(-6 * MinPositiveValue, Math.scalb(-26 * MinNormal, -54)) // even up
    assertSameDouble(-7 * MinPositiveValue, Math.scalb(-27 * MinNormal, -54))
    assertSameDouble(-7 * MinPositiveValue, Math.scalb(-28 * MinNormal, -54)) // exact
    assertSameDouble(-7 * MinPositiveValue, Math.scalb(-29 * MinNormal, -54))
    assertSameDouble(-8 * MinPositiveValue, Math.scalb(-30 * MinNormal, -54)) // even down
    assertSameDouble(-8 * MinPositiveValue, Math.scalb(-31 * MinNormal, -54))

    // Overflow
    assertSameDouble(PositiveInfinity, Math.scalb(25.0, 2000))
    assertSameDouble(PositiveInfinity, Math.scalb(25.0, Int.MaxValue))
    assertSameDouble(NegativeInfinity, Math.scalb(-25.0, 2000))
    assertSameDouble(NegativeInfinity, Math.scalb(-25.0, Int.MaxValue))

    // Underflow
    assertSameDouble(+0.0, Math.scalb(25.0, -2000))
    assertSameDouble(+0.0, Math.scalb(25.0, Int.MinValue))
    assertSameDouble(-0.0, Math.scalb(-25.0, -2000))
    assertSameDouble(-0.0, Math.scalb(-25.0, Int.MinValue))

    // Limits at the overflow boundary
    assertSameDouble(MaxValue, Math.scalb(7.999999999999999, 1021))
    assertSameDouble(PositiveInfinity, Math.scalb(8.0, 1021))

    // Limits at the underflow boundary
    assertSameDouble(MinPositiveValue, Math.scalb(3.0, -1076)) // mantissa pattern is 1.1000...
    assertSameDouble(MinPositiveValue, Math.scalb(2.0000000000000004, -1076)) // mantissa pattern is 1.00...001
    assertSameDouble(+0.0, Math.scalb(2.0, -1076))
  }

  @Test def scalbFloat(): Unit = {
    import java.lang.Float.{MIN_NORMAL => MinNormal}
    import Float.{PositiveInfinity, NegativeInfinity, MinPositiveValue, MaxValue, NaN}

    // Specials
    for {
      special <- List(+0.0f, -0.0f, PositiveInfinity, NegativeInfinity, NaN)
      scaleFactor <- List(0, 1, -1, 50, -50, 10000, -10000, Int.MinValue, Int.MaxValue)
    } {
      assertSameFloat(s"scalb($special, $scaleFactor)", special, Math.scalb(special, scaleFactor))
    }

    // Normal-to-normal
    assertSameFloat(10.5f, Math.scalb(5.25f, 1))
    assertSameFloat(-10.5f, Math.scalb(-5.25f, 1))
    assertSameFloat(5.25f, Math.scalb(10.5f, -1))
    assertSameFloat(20.0f * MinNormal, Math.scalb(5.0f * MinNormal, 2))
    assertSameFloat(5.0f * MinNormal, Math.scalb(20.0f * MinNormal, -2))

    // Subnormal-to-subnormal
    assertSameFloat(20 * MinPositiveValue, Math.scalb(5 * MinPositiveValue, 2))
    assertSameFloat(-20 * MinPositiveValue, Math.scalb(-5 * MinPositiveValue, 2))
    assertSameFloat(5 * MinPositiveValue, Math.scalb(20 * MinPositiveValue, -2))

    // Subnormal-to-subnormal with rounding
    assertSameFloat(6 * MinPositiveValue, Math.scalb(25 * MinPositiveValue, -2))
    assertSameFloat(6 * MinPositiveValue, Math.scalb(26 * MinPositiveValue, -2)) // even down
    assertSameFloat(7 * MinPositiveValue, Math.scalb(27 * MinPositiveValue, -2))
    assertSameFloat(7 * MinPositiveValue, Math.scalb(28 * MinPositiveValue, -2)) // exact
    assertSameFloat(7 * MinPositiveValue, Math.scalb(29 * MinPositiveValue, -2))
    assertSameFloat(8 * MinPositiveValue, Math.scalb(30 * MinPositiveValue, -2)) // even up
    assertSameFloat(8 * MinPositiveValue, Math.scalb(31 * MinPositiveValue, -2))
    assertSameFloat(-6 * MinPositiveValue, Math.scalb(-25 * MinPositiveValue, -2))
    assertSameFloat(-6 * MinPositiveValue, Math.scalb(-26 * MinPositiveValue, -2)) // even up
    assertSameFloat(-7 * MinPositiveValue, Math.scalb(-27 * MinPositiveValue, -2))
    assertSameFloat(-7 * MinPositiveValue, Math.scalb(-28 * MinPositiveValue, -2)) // exact
    assertSameFloat(-7 * MinPositiveValue, Math.scalb(-29 * MinPositiveValue, -2))
    assertSameFloat(-8 * MinPositiveValue, Math.scalb(-30 * MinPositiveValue, -2)) // even down
    assertSameFloat(-8 * MinPositiveValue, Math.scalb(-31 * MinPositiveValue, -2))

    // Subnormal-to-normal
    assertSameFloat(40 * MinNormal, Math.scalb(0.625f * MinNormal, 6))
    assertSameFloat(2.5f * MinNormal, Math.scalb(0.625f * MinNormal, 2))
    assertSameFloat(-40 * MinNormal, Math.scalb(-0.625f * MinNormal, 6))
    assertSameFloat(-2.5f * MinNormal, Math.scalb(-0.625f * MinNormal, 2))

    // Normal-to-subnormal
    assertSameFloat(0.625f * MinNormal, Math.scalb(40 * MinNormal, -6))
    assertSameFloat(0.625f * MinNormal, Math.scalb(2.5f * MinNormal, -2))
    assertSameFloat(-0.625f * MinNormal, Math.scalb(-40 * MinNormal, -6))
    assertSameFloat(-0.625f * MinNormal, Math.scalb(-2.5f * MinNormal, -2))

    // Normal-to-subnormal with rounding
    assertSameFloat(6 * MinPositiveValue, Math.scalb(25 * MinNormal, -25))
    assertSameFloat(6 * MinPositiveValue, Math.scalb(26 * MinNormal, -25)) // even down
    assertSameFloat(7 * MinPositiveValue, Math.scalb(27 * MinNormal, -25))
    assertSameFloat(7 * MinPositiveValue, Math.scalb(28 * MinNormal, -25)) // exact
    assertSameFloat(7 * MinPositiveValue, Math.scalb(29 * MinNormal, -25))
    assertSameFloat(8 * MinPositiveValue, Math.scalb(30 * MinNormal, -25)) // even up
    assertSameFloat(8 * MinPositiveValue, Math.scalb(31 * MinNormal, -25))
    assertSameFloat(-6 * MinPositiveValue, Math.scalb(-25 * MinNormal, -25))
    assertSameFloat(-6 * MinPositiveValue, Math.scalb(-26 * MinNormal, -25)) // even up
    assertSameFloat(-7 * MinPositiveValue, Math.scalb(-27 * MinNormal, -25))
    assertSameFloat(-7 * MinPositiveValue, Math.scalb(-28 * MinNormal, -25)) // exact
    assertSameFloat(-7 * MinPositiveValue, Math.scalb(-29 * MinNormal, -25))
    assertSameFloat(-8 * MinPositiveValue, Math.scalb(-30 * MinNormal, -25)) // even down
    assertSameFloat(-8 * MinPositiveValue, Math.scalb(-31 * MinNormal, -25))

    // Overflow
    assertSameFloat(PositiveInfinity, Math.scalb(25.0f, 300))
    assertSameFloat(PositiveInfinity, Math.scalb(25.0f, Int.MaxValue))
    assertSameFloat(NegativeInfinity, Math.scalb(-25.0f, 300))
    assertSameFloat(NegativeInfinity, Math.scalb(-25.0f, Int.MaxValue))

    // Underflow
    assertSameFloat(+0.0f, Math.scalb(25.0f, -300))
    assertSameFloat(+0.0f, Math.scalb(25.0f, Int.MinValue))
    assertSameFloat(-0.0f, Math.scalb(-25.0f, -300))
    assertSameFloat(-0.0f, Math.scalb(-25.0f, Int.MinValue))

    // Limits at the overflow boundary
    assertSameFloat(MaxValue, Math.scalb(7.9999995f, 125))
    assertSameFloat(PositiveInfinity, Math.scalb(8.0f, 125))

    // Limits at the underflow boundary
    assertSameFloat(MinPositiveValue, Math.scalb(3.0f, -151)) // mantissa pattern is 1.1000...
    assertSameFloat(MinPositiveValue, Math.scalb(2.0000002f, -151)) // mantissa pattern is 1.00...001
    assertSameFloat(+0.0f, Math.scalb(2.0f, -151))
  }
}
