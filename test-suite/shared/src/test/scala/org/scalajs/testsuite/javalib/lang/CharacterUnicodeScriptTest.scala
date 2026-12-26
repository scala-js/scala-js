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

import java.lang.Character.UnicodeScript

import org.junit.Test
import org.junit.Assert._

import org.scalajs.testsuite.utils.AssertThrows.assertThrows
import org.scalajs.testsuite.utils.Platform.executingInJVM

class CharacterUnicodeScriptTest {
  @Test
  def testName(): Unit = {
    assertEquals("LATIN", UnicodeScript.LATIN.name())
    assertEquals("GREEK", UnicodeScript.GREEK.name())
    assertEquals("COMMON", UnicodeScript.COMMON.name())
    assertEquals("INHERITED", UnicodeScript.INHERITED.name())
    assertEquals("UNKNOWN", UnicodeScript.UNKNOWN.name())
    assertEquals("SIGNWRITING", UnicodeScript.SIGNWRITING.name())
    assertEquals("OL_CHIKI", UnicodeScript.OL_CHIKI.name())
  }

  @Test
  def testOrdinal(): Unit = {
    val values = UnicodeScript.values()
    assert(values.length > 150)

    for ((script, index) <- values.zipWithIndex)
      assertEquals(index, script.ordinal())
  }

  @Test
  def testForName(): Unit = {
    import UnicodeScript.forName

    def assertFail(scriptName: String): Unit =
      assertThrows(classOf[IllegalArgumentException], forName(scriptName))

    assertEquals(UnicodeScript.LATIN, forName("LATIN"))
    assertEquals(UnicodeScript.LATIN, forName("laTiN"))
    assertFail("LATIN  ")
    assertFail(" LATIN")

    assertEquals(UnicodeScript.SIGNWRITING, forName("SignWriting"))
    assertFail("Sign_Writing")

    assertEquals(UnicodeScript.OL_CHIKI, forName("ol_CHIki"))
    assertFail("olchiki")

    assertEquals(UnicodeScript.UNKNOWN, forName("unknown"))
    assertEquals(UnicodeScript.UNKNOWN, forName("Zzzz"))
    assertEquals(UnicodeScript.INHERITED, forName("inherited"))
    assertEquals(UnicodeScript.INHERITED, forName("Zinh"))
    assertEquals(UnicodeScript.COMMON, forName("Common"))
    assertEquals(UnicodeScript.COMMON, forName("Zyyy"))

    // Secondary aliases are apparently not supported
    assertFail("Qaai")

    assertFail("")

    // Case-insensitivity is full Unicode ...
    assertEquals(UnicodeScript.LATIN, forName("latın")) // dotless i
    assertEquals(UnicodeScript.SIGNWRITING, forName("ſignWrIting")) // long s

    // ... but only when it suits the JVM, apparently
    if (!executingInJVM) {
      assertEquals(UnicodeScript.LATIN, forName("latİn")) // uppercase I with dot above
      assertEquals(UnicodeScript.GREEK, forName("GreeK")) // Kelvin sign
    }
  }
}
