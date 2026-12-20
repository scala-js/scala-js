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

package org.scalajs.testsuite.compiler

import org.junit.Test
import org.junit.Assert._
import org.junit.Assume._

import org.scalajs.testsuite.utils.Platform._

class EqTest {

  @noinline
  private def hide[A](x: A): A = x

  /** Test that `eq` and `ne` have the additional guarantees provided by
   *  Scala.js for instances of hijacked classes.
   *
   *  These tests would be too restrictive on the JVM.
   */
  @Test
  def testEqNeHijackedClasses(): Unit = {
    assumeFalse("Scala.js hijacked class-specific", executingInJVM)

    @noinline def testNoInline(expected: Boolean, x: Any, y: Any): Unit = {
      assertEquals(expected, x.asInstanceOf[AnyRef] eq y.asInstanceOf[AnyRef])
      assertEquals(!expected, x.asInstanceOf[AnyRef] ne y.asInstanceOf[AnyRef])
    }

    @inline def test(expected: Boolean, x: Any, y: Any): Unit = {
      testNoInline(expected, x, y)
      assertEquals(expected, x.asInstanceOf[AnyRef] eq y.asInstanceOf[AnyRef])
      assertEquals(!expected, x.asInstanceOf[AnyRef] ne y.asInstanceOf[AnyRef])
    }

    val o1 = new Object
    val o2 = new Object

    val t1 = ("foo", "bar")
    val t2 = ("foo", "bar")

    test(true, o1, o1)
    test(false, o1, o2)
    test(true, t1, t1)
    test(false, t1, t2)
    test(true, "foo", "foo")
    test(false, "foo", "bar")
    test(true, Double.NaN, Double.NaN)
    test(true, 0.0, 0.0)
    test(true, -0.0, -0.0)
    test(false, 0.0, -0.0)
    test(true, 0, 0.0)
    test(true, 5, 5)
    test(false, 5, 4)
  }

  /** Whitebox testing of optimized code paths generated in Wasm. */
  @Test
  def testOptimizedEqPaths(): Unit = {
    @inline
    def test(expected: Boolean, x: Any, y: Any): Unit = {
      assertEquals(expected, x.asInstanceOf[AnyRef] eq y.asInstanceOf[AnyRef])
      assertEquals(expected, y.asInstanceOf[AnyRef] eq x.asInstanceOf[AnyRef])
      assertEquals(!expected, x.asInstanceOf[AnyRef] ne y.asInstanceOf[AnyRef])
      assertEquals(!expected, y.asInstanceOf[AnyRef] ne x.asInstanceOf[AnyRef])
    }

    @noinline
    def testStringBoolean(expected: Boolean, x: String, y: java.lang.Boolean): Unit =
      test(expected, x, y)

    testStringBoolean(false, "foo", java.lang.Boolean.FALSE)
    testStringBoolean(false, "foo", null)
    testStringBoolean(false, null, java.lang.Boolean.FALSE)
    testStringBoolean(true, null, null)

    @noinline
    def testAnyByte(expected: Boolean, x: Any, y: Byte): Unit =
      test(expected, x, y)

    @noinline
    def testNumberByte(expected: Boolean, x: Number, y: Byte): Unit = {
      test(expected, x, y)
      testAnyByte(expected, x, y)
    }

    testNumberByte(false, 5.toByte, 6)
    testNumberByte(false, 5.5, 5)
    testNumberByte(false, Double.NaN, 5)
    testNumberByte(false, null, 5)
    testNumberByte(true, 5.toByte, 5) // jl.Byte values are cached even on the JVM
    testNumberByte(!executingInJVM, hide(5.0), 5) // force a double box
    testNumberByte(!executingInJVM, 5, 5)

    @noinline
    def testAnyNaN(expected: Boolean, x: Any): Unit =
      test(expected, x, Double.NaN)

    if (!executingInJVM) {
      testAnyNaN(true, Double.NaN)
      testAnyNaN(true, Float.NaN)
    }
    testAnyNaN(false, 5.0)
    testAnyNaN(false, null)
    testAnyNaN(false, "foo")
    testAnyNaN(false, 5)
    testAnyNaN(false, true)
  }
}
