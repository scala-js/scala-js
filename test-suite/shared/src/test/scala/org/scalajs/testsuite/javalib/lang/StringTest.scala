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

import java.nio.charset.Charset

import org.junit.Test
import org.junit.Assert._
import org.junit.Assume._

import org.scalajs.testsuite.utils.AssertThrows.{assertThrows, assertThrowsNPEIfCompliant}
import org.scalajs.testsuite.utils.Platform._

import scala.scalajs.LinkingInfo.{linkTimeIf, moduleKind}
import scala.scalajs.LinkingInfo.ModuleKind.WasmModule

class StringTest {

  @Test def lengthTest(): Unit = {
    assertEquals(8, "Scala.js".length)
    assertEquals(0, "".length)
  }

  @Test def intern(): Unit = {
    val s = "Scala.js"
    assertEquals(s, s.intern)
  }

  @Test def equalsTest(): Unit = {
    assertTrue("Scala.js".equals("Scala.js"))
    assertFalse("Scala.js".equals("Java"))
  }

  @Test def equalsIgnoreCase(): Unit = {
    assertTrue("Scala.JS".equalsIgnoreCase("Scala.js"))
    assertTrue("åløb".equalsIgnoreCase("ÅLØb"))
    assertFalse("Scala.js".equalsIgnoreCase("Java"))
    assertFalse("Scala.js".equalsIgnoreCase(null))

    // Case folding that changes the string length are not supported,
    // therefore ligatures are not equal to their expansion.
    // U+FB00 LATIN SMALL LIGATURE FF
    assertFalse("Eﬀet".equalsIgnoreCase("effEt"))
    assertFalse("Eﬀet".equalsIgnoreCase("eFFEt"))

    // "ı" and 'i' are considered equal, as well as their uppercase variants
    assertTrue("ıiIİ ıiIİ ıiIİ ıiIİ".equalsIgnoreCase("ıııı iiii IIII İİİİ"))

    // null is a valid input
    assertFalse("foo".equalsIgnoreCase(null))

    // #5283 Case folding is done by code point

    /* Letters from the Warang Citi script.
     * "𑢹𑣗𑣁𑣜𑣊 𑣏𑣂𑣕𑣂" is the native name for "Warang Citi"
     */
    assertTrue(
        // "𑢹𑣗𑣁𑣜𑣊" == "𑣙𑣗𑣁𑣜𑣊"; folding on the the first code point
        "\ud806\udcb9\ud806\udcd7\ud806\udcc1\ud806\udcdc\ud806\udcca".equalsIgnoreCase(
            "\ud806\udcd9\ud806\udcd7\ud806\udcc1\ud806\udcdc\ud806\udcca"))
    assertTrue(
        // "𑢹𑣗𑣁𑣜𑣊" == "𑢹𑢷𑢡𑢼𑢪"; folding on the second code point and following
        "\ud806\udcb9\ud806\udcd7\ud806\udcc1\ud806\udcdc\ud806\udcca".equalsIgnoreCase(
            "\ud806\udcb9\ud806\udcb7\ud806\udca1\ud806\udcbc\ud806\udcaa"))
    assertFalse(
        // "𑢹𑣗𑣁𑣜𑣊" != "𑣙𑣗𑣁𑣏𑣊"; mimatch on the next-to-last code point
        "\ud806\udcb9\ud806\udcd7\ud806\udcc1\ud806\udcdc\ud806\udcca".equalsIgnoreCase(
            "\ud806\udcd9\ud806\udcd7\ud806\udcc1\ud806\udccf\ud806\udcca"))
  }

  @Test def compareTo(): Unit = {
    assertEquals(3, "Scala.js".compareTo("Scala"))
    assertEquals(0, "Scala.js".compareTo("Scala.js"))
    assertEquals(-15, "Scala.js".compareTo("banana"))
  }

  @Test def compareToIgnoreCase(): Unit = {
    assertEquals(0, "Scala.JS".compareToIgnoreCase("Scala.js"))
    assertEquals(3, "Scala.JS".compareToIgnoreCase("scala"))
    assertEquals(0, "åløb".compareToIgnoreCase("ÅLØB"))
    assertEquals(-9, "Java".compareToIgnoreCase("Scala"))

    // Case folding that changes the string length are not supported,
    // therefore ligatures are not equal to their expansion.
    // U+FB00 LATIN SMALL LIGATURE FF
    assertEquals(64154, "Eﬀet".compareToIgnoreCase("effEt"))
    assertEquals(64154, "Eﬀet".compareToIgnoreCase("eFFEt"))

    // "ı" and 'i' are considered equal, as well as their uppercase variants
    assertEquals(0, "ıiIİ ıiIİ ıiIİ ıiIİ".compareToIgnoreCase("ıııı iiii IIII İİİİ"))

    // #5283 Case folding is done by code point

    /* Letters from the Warang Citi script.
     * "𑢹𑣗𑣁𑣜𑣊 𑣏𑣂𑣕𑣂" is the native name for "Warang Citi"
     */
    assertEquals(
        // "𑢹𑣗𑣁𑣜𑣊" == "𑣙𑣗𑣁𑣜𑣊"; folding on the the first code point
        0,
        "\ud806\udcb9\ud806\udcd7\ud806\udcc1\ud806\udcdc\ud806\udcca".compareToIgnoreCase(
            "\ud806\udcd9\ud806\udcd7\ud806\udcc1\ud806\udcdc\ud806\udcca"))
    assertEquals(
        // "𑢹𑣗𑣁𑣜𑣊" == "𑢹𑢷𑢡𑢼𑢪"; folding on the second code point and following
        0,
        "\ud806\udcb9\ud806\udcd7\ud806\udcc1\ud806\udcdc\ud806\udcca".compareToIgnoreCase(
            "\ud806\udcb9\ud806\udcb7\ud806\udca1\ud806\udcbc\ud806\udcaa"))
    assertEquals(
        // "𑢹𑣗𑣁𑣜𑣊" > "𑣙𑣗𑣁𑣏𑣊"; mismatch on the next-to-last code point
        13,
        "\ud806\udcb9\ud806\udcd7\ud806\udcc1\ud806\udcdc\ud806\udcca".compareToIgnoreCase(
            "\ud806\udcd9\ud806\udcd7\ud806\udcc1\ud806\udccf\ud806\udcca"))
    assertEquals(
        // "𑣙𑣗𑣁𑢯𑣊" < "𑢹𑣗𑣁𑣜𑣊"; mismatch on the next-to-last code point; diff on the folded CPs
        -13,
        "\ud806\udcd9\ud806\udcd7\ud806\udcc1\ud806\udcaf\ud806\udcca".compareToIgnoreCase(
            "\ud806\udcb9\ud806\udcd7\ud806\udcc1\ud806\udcdc\ud806\udcca"))
  }

  @Test def isEmpty(): Unit = {
    assertFalse("Scala.js".isEmpty)
    assertTrue("".isEmpty)
  }

  @Test def contains(): Unit = {
    assertTrue("Scala.js".contains("Scala"))
    assertTrue("Scala.js".contains("Scala.js"))
    assertTrue("ananas".contains("na"))
    assertFalse("Scala.js".contains("scala"))
  }

  @Test def startWith(): Unit = {
    assertTrue("Scala.js".startsWith("Scala"))
    assertTrue("Scala.js".startsWith("Scala.js"))
    assertFalse("Scala.js".startsWith("scala"))
    assertTrue("ananas".startsWith("an"))

    assertThrowsNPEIfCompliant("ananas".startsWith(null))
  }

  @Test def endsWith(): Unit = {
    assertTrue("Scala.js".endsWith("js"))
    assertTrue("Scala.js".endsWith("Scala.js"))
    assertFalse("Scala.js".endsWith("JS"))
    assertTrue("banana".endsWith("na"))
    assertFalse("Scala.js".endsWith("Scala.js!"))
    assertFalse("".endsWith("a"))

    assertThrowsNPEIfCompliant("banana".endsWith(null))
  }

  @Test def indexOfString(): Unit = {
    assertEquals(6, "Scala.js".indexOf("js"))
    assertEquals(0, "Scala.js".indexOf("Scala.js"))
    assertEquals(1, "ananas".indexOf("na"))
    assertEquals(-1, "Scala.js".indexOf("Java"))

    assertEquals(0, "babar".indexOf("ba", 0))
    assertEquals(2, "babar".indexOf("ba", 1))
    assertEquals(2, "babar".indexOf("ba", 2))
    assertEquals(-1, "babar".indexOf("ba", 3))

    assertEquals(0, "Scala.js".indexOf("Scala", -5))
    assertEquals(0, "Scala.js".indexOf("", -5))
    assertEquals(8, "Scala.js".indexOf("", 8))
    assertEquals(8, "Scala.js".indexOf("", 9))
    assertEquals(-1, "Scala.js".indexOf("Scala", 9))
  }

  @Test def indexOfInt(): Unit = {
    assertEquals(0, "abc\uD834\uDF06def\uD834\uDF06def".indexOf(0x61))
    assertEquals(3, "abc\uD834\uDF06def\uD834\uDF06def".indexOf(0x1d306))
    assertEquals(3, "abc\uD834\uDF06def\uD834\uDF06def".indexOf(0xd834))
    assertEquals(4, "abc\uD834\uDF06def\uD834\uDF06def".indexOf(0xdf06))
    assertEquals(5, "abc\uD834\uDF06def\uD834\uDF06def".indexOf(0x64))
  }

  @Test def lastIndexOfString(): Unit = {
    assertEquals(0, "Scala.js".lastIndexOf("Scala.js"))
    assertEquals(3, "ananas".lastIndexOf("na"))
    assertEquals(-1, "Scala.js".lastIndexOf("Java"))

    assertEquals(0, "babar".lastIndexOf("ba", 0))
    assertEquals(0, "babar".lastIndexOf("ba", 1))
    assertEquals(2, "babar".lastIndexOf("ba", 2))
    assertEquals(2, "babar".lastIndexOf("ba", 3))

    assertEquals(-1, "Negative index".lastIndexOf("N", -5))
    assertEquals(-1, "ananas".lastIndexOf("", -1))
    assertEquals(3, "ananas".lastIndexOf("na", 100))
    assertEquals(6, "ananas".lastIndexOf("", 100))
  }

  @Test def lastIndexOfInt(): Unit = {
    assertEquals(0, "abc\uD834\uDF06def\uD834\uDF06def".lastIndexOf(0x61))
    assertEquals(8, "abc\uD834\uDF06def\uD834\uDF06def".lastIndexOf(0x1d306))
    assertEquals(8, "abc\uD834\uDF06def\uD834\uDF06def".lastIndexOf(0xd834))
    assertEquals(9, "abc\uD834\uDF06def\uD834\uDF06def".lastIndexOf(0xdf06))
    assertEquals(10, "abc\uD834\uDF06def\uD834\uDF06def".lastIndexOf(0x64))
    assertEquals(-1, "abc\uD834\uDF06def\uD834\uDF06def".lastIndexOf(0x64, -1))
  }

  @Test def toUpperCase(): Unit =
    assertEquals("SCALA.JS", "Scala.js".toUpperCase())

  @Test def toLowerCase(): Unit =
    assertEquals("scala.js", "Scala.js".toLowerCase())

  @Test def toLowerCaseSpecialCasingFromScalaNative(): Unit = {
    assertEquals("\u0069\u0307", "\u0130".toLowerCase()) // İ to i̇
    assertEquals("iíìĩi\u0307", "IÍÌĨİ".toLowerCase())

    /* Greek lower letter sigma exists in two forms:
     * \u03c3 'σ' - is standard lower case variant
     * \u03c2 'ς' - is used when it's final cased character in given word
     */
    assertEquals("σ", "Σ".toLowerCase())
    assertEquals("σς", "ΣΣ".toLowerCase())
    assertEquals("dς", "DΣ".toLowerCase())
    assertEquals("dσς aσς bσc", "DΣΣ AΣΣ BΣC".toLowerCase())
    assertEquals(
      "dσς a\ud804\udc00σ\ud804\udc00σ\ud804\udc00 bσc",
      "DΣΣ A\ud804\udc00Σ\ud804\udc00Σ\ud804\udc00 BΣC".toLowerCase()
    )
    assertEquals("dσσa", "DΣΣA".toLowerCase())
    assertEquals("dσς", "DΣΣ".toLowerCase())

    // \u02b9 is not cased character, but it is case-ignorable
    assertEquals("dσ\u02b9\u02b9ς\u02b9\u02b9", "DΣ\u02b9\u02b9Σ\u02b9\u02b9".toLowerCase())
    assertEquals("dσ\u02b9\u02b9σ\u02b9\u02b9z", "DΣ\u02b9\u02b9Σ\u02b9\u02b9Z".toLowerCase())

    /* From https://www.unicode.org/versions/Unicode17.0.0/core-spec/chapter-3/#G34000
     * in of the paragraphs under Table 3-17:
     *
     * > The regular-expression operator * in Table 3-17 is “possessive,”
     * > consuming as many characters as possible, with no backup.
     * > This is significant in the case of Final_Sigma, because the sets of
     * > case-ignorable and cased characters are not disjoint:
     * > for example, they both contain U+0345 COMBINING GREEK YPOGEGRAMMENI.
     * > Thus, the Before condition is not satisfied if C is preceded by only
     * > U+0345, but would be satisfied by the sequence
     * > <capital-alpha, ypogegrammeni>. Similarly, the After condition is
     * > satisfied if C is only followed by ypogegrammeni, but would not
     * > satisfied by the sequence <ypogegrammeni, capital-alpha>.
     *
     * Because of https://bugs.openjdk.org/browse/JDK-8133167, the JDK does
     * not always do the right thing here. And because GCC runs on the JDK and
     * constant-folds calls to `toLowerCase()`, it also breaks the same cases.
     */
    assertEquals("\u0345σ", "\u0345Σ".toLowerCase())
    assertEquals("\u03b1\u0345ς", "\u0391\u0345Σ".toLowerCase())
    assertEquals("xσ\u0345\u03b1", "xΣ\u0345\u0391".toLowerCase())
    if (!executingInJVM && !usesClosureCompiler) {
      assertEquals("xς\u0345", "xΣ\u0345".toLowerCase())
      assertEquals("\u03B1\u0345ς\u0345", "\u0391\u0345Σ\u0345".toLowerCase())
    }

    assertEquals("\u03b1\u0345σ\u0345\u03b1", "\u0391\u0345Σ\u0345\u0391".toLowerCase())
  }

  @Test def toCaseGreekText(): Unit = {
    // The expected results were computed on Node.js v26

    val text = {
      "ΚΑΤΑ ΚΤΗΣΙΦΩΝΤΟΣ Τὴν μὲν παρασκευὴν ὁρᾶτε, ὦ ἄνδρες Ἀθηναῖοι, καὶ τὴν " +
      "παράταξιν ὅση γεγένηται, καὶ τὰς κατὰ τὴν ἀγορὰν δεήσεις, αἷς κέχρηνταί " +
      "τινες ὑπὲρ τοῦ τὰ μέτρια καὶ τὰ συνήθη μὴ γίγνεσθαι ἐν τῇ πόλει· ἐγὼ δὲ " +
      "πεπιστευκὼς ἥκω πρῶτον μὲν τοῖς θεοῖς, δεύτερον δὲ τοῖς νόμοις καὶ ὑμῖν, " +
      "ἡγούμενος οὐδεμίαν παρασκευὴν μεῖζον ἰσχύειν παρ’ ὑμῖν τῶν νόμων καὶ τῶν " +
      "δικαίων."
    }

    assertEquals(
      "ΚΑΤΑ ΚΤΗΣΙΦΩΝΤΟΣ ΤῊΝ ΜῈΝ ΠΑΡΑΣΚΕΥῊΝ ὉΡΑ͂ΤΕ, Ὦ ἌΝΔΡΕΣ ἈΘΗΝΑΙ͂ΟΙ, ΚΑῚ ΤῊΝ " +
      "ΠΑΡΆΤΑΞΙΝ ὍΣΗ ΓΕΓΈΝΗΤΑΙ, ΚΑῚ ΤᾺΣ ΚΑΤᾺ ΤῊΝ ἈΓΟΡᾺΝ ΔΕΉΣΕΙΣ, ΑἿΣ ΚΈΧΡΗΝΤΑΊ " +
      "ΤΙΝΕΣ ὙΠῈΡ ΤΟΥ͂ ΤᾺ ΜΈΤΡΙΑ ΚΑῚ ΤᾺ ΣΥΝΉΘΗ ΜῊ ΓΊΓΝΕΣΘΑΙ ἘΝ ΤΗ͂Ι ΠΌΛΕΙ· ἘΓῺ ΔῈ " +
      "ΠΕΠΙΣΤΕΥΚῺΣ ἭΚΩ ΠΡΩ͂ΤΟΝ ΜῈΝ ΤΟΙ͂Σ ΘΕΟΙ͂Σ, ΔΕΎΤΕΡΟΝ ΔῈ ΤΟΙ͂Σ ΝΌΜΟΙΣ ΚΑῚ ὙΜΙ͂Ν, " +
      "ἩΓΟΎΜΕΝΟΣ ΟΥ̓ΔΕΜΊΑΝ ΠΑΡΑΣΚΕΥῊΝ ΜΕΙ͂ΖΟΝ ἸΣΧΎΕΙΝ ΠΑΡ’ ὙΜΙ͂Ν ΤΩ͂Ν ΝΌΜΩΝ ΚΑῚ ΤΩ͂Ν " +
      "ΔΙΚΑΊΩΝ.",
      text.toUpperCase()
    )

    assertEquals(
      "κατα κτησιφωντος τὴν μὲν παρασκευὴν ὁρᾶτε, ὦ ἄνδρες ἀθηναῖοι, καὶ τὴν " +
      "παράταξιν ὅση γεγένηται, καὶ τὰς κατὰ τὴν ἀγορὰν δεήσεις, αἷς κέχρηνταί " +
      "τινες ὑπὲρ τοῦ τὰ μέτρια καὶ τὰ συνήθη μὴ γίγνεσθαι ἐν τῇ πόλει· ἐγὼ δὲ " +
      "πεπιστευκὼς ἥκω πρῶτον μὲν τοῖς θεοῖς, δεύτερον δὲ τοῖς νόμοις καὶ ὑμῖν, " +
      "ἡγούμενος οὐδεμίαν παρασκευὴν μεῖζον ἰσχύειν παρ’ ὑμῖν τῶν νόμων καὶ τῶν " +
      "δικαίων.",
      text.toLowerCase()
    )

    assertEquals(
      "κατα κτησιφωντος τὴν μὲν παρασκευὴν ὁρᾶτε, ὦ ἄνδρες ἀθηναῖοι, καὶ τὴν " +
      "παράταξιν ὅση γεγένηται, καὶ τὰς κατὰ τὴν ἀγορὰν δεήσεις, αἷς κέχρηνταί " +
      "τινες ὑπὲρ τοῦ τὰ μέτρια καὶ τὰ συνήθη μὴ γίγνεσθαι ἐν τῆι πόλει· ἐγὼ δὲ " +
      "πεπιστευκὼς ἥκω πρῶτον μὲν τοῖς θεοῖς, δεύτερον δὲ τοῖς νόμοις καὶ ὑμῖν, " +
      "ἡγούμενος οὐδεμίαν παρασκευὴν μεῖζον ἰσχύειν παρ’ ὑμῖν τῶν νόμων καὶ τῶν " +
      "δικαίων.",
      text.toUpperCase().toLowerCase()
    )

    assertEquals(
      "ΚΑΤΑ ΚΤΗΣΙΦΩΝΤΟΣ ΤῊΝ ΜῈΝ ΠΑΡΑΣΚΕΥῊΝ ὉΡΑ͂ΤΕ, Ὦ ἌΝΔΡΕΣ ἈΘΗΝΑΙ͂ΟΙ, ΚΑῚ ΤῊΝ " +
      "ΠΑΡΆΤΑΞΙΝ ὍΣΗ ΓΕΓΈΝΗΤΑΙ, ΚΑῚ ΤᾺΣ ΚΑΤᾺ ΤῊΝ ἈΓΟΡᾺΝ ΔΕΉΣΕΙΣ, ΑἿΣ ΚΈΧΡΗΝΤΑΊ " +
      "ΤΙΝΕΣ ὙΠῈΡ ΤΟΥ͂ ΤᾺ ΜΈΤΡΙΑ ΚΑῚ ΤᾺ ΣΥΝΉΘΗ ΜῊ ΓΊΓΝΕΣΘΑΙ ἘΝ ΤΗ͂Ι ΠΌΛΕΙ· ἘΓῺ ΔῈ " +
      "ΠΕΠΙΣΤΕΥΚῺΣ ἭΚΩ ΠΡΩ͂ΤΟΝ ΜῈΝ ΤΟΙ͂Σ ΘΕΟΙ͂Σ, ΔΕΎΤΕΡΟΝ ΔῈ ΤΟΙ͂Σ ΝΌΜΟΙΣ ΚΑῚ ὙΜΙ͂Ν, " +
      "ἩΓΟΎΜΕΝΟΣ ΟΥ̓ΔΕΜΊΑΝ ΠΑΡΑΣΚΕΥῊΝ ΜΕΙ͂ΖΟΝ ἸΣΧΎΕΙΝ ΠΑΡ’ ὙΜΙ͂Ν ΤΩ͂Ν ΝΌΜΩΝ ΚΑῚ ΤΩ͂Ν " +
      "ΔΙΚΑΊΩΝ.",
      text.toLowerCase().toUpperCase()
    )
  }

  @Test def charAt(): Unit = {
    @noinline def testNoInline(expected: Char, s: String, i: Int): Unit =
      assertEquals(expected, s.charAt(i))

    @inline def test(expected: Char, s: String, i: Int): Unit = {
      testNoInline(expected, s, i)
      assertEquals(expected, s.charAt(i))
    }

    test('S', "Scala.js", 0)
    test('.', "Scala.js", 5)
    test('s', "Scala.js", 7)
    test('o', "foo", 1)
  }

  @Test def charAtIndexOutOfBounds(): Unit = {
    assumeTrue("Assuming compliant StringIndexOutOfBounds",
        hasCompliantStringIndexOutOfBounds)

    def test(s: String, i: Int): Unit = {
      val e = assertThrows(classOf[StringIndexOutOfBoundsException], s.charAt(i))
      assertTrue(e.getMessage(), e.getMessage().contains(i.toString()))
    }

    test("foo", -1)
    test("foo", -10000)
    test("foo", Int.MinValue)
    test("foo", 3)
    test("foo", 10000)
    test("foo", Int.MaxValue)

    test("", -1)
    test("", 0)
    test("", 1)

    // Test non-constant-folding
    assertThrows(classOf[StringIndexOutOfBoundsException], "foo".charAt(4))
  }

  @Test def codePointAt(): Unit = {
    // String that starts with a BMP symbol
    assertEquals(0x61, "abc\uD834\uDF06def".codePointAt(0))
    assertEquals(0x1d306, "abc\uD834\uDF06def".codePointAt(3))
    assertEquals(0xdf06, "abc\uD834\uDF06def".codePointAt(4))
    assertEquals(0x64, "abc\uD834\uDF06def".codePointAt(5))

    // String that starts with an astral symbol
    assertEquals(0x1d306, "\uD834\uDF06def".codePointAt(0))
    assertEquals(0xdf06, "\uD834\uDF06def".codePointAt(1))

    // Lone high surrogates
    assertEquals(0xd834, "\uD834abc".codePointAt(0))

    // Lone low surrogates
    assertEquals(0xdf06, "\uDF06abc".codePointAt(0))
    assertEquals(0xd834, "abc\uD834".codePointAt(3))
  }

  @Test def codePointAtIndexOutOfBounds(): Unit = {
    assumeTrue("Assuming compliant StringIndexOutOfBounds",
        hasCompliantStringIndexOutOfBounds)

    assertThrows(classOf[StringIndexOutOfBoundsException],
        "abc\ud834\udf06def".codePointAt(-1))
    assertThrows(classOf[StringIndexOutOfBoundsException],
        "abc\ud834\udf06def".codePointAt(8))
    assertThrows(classOf[StringIndexOutOfBoundsException],
        "abc\ud834\udf06def".codePointAt(15))
  }

  @Test def codePointBefore(): Unit = {
    assertEquals(0x61, "abc\ud834\udf06def".codePointBefore(1))
    assertEquals(0x1d306, "abc\ud834\udf06def".codePointBefore(5))
    assertEquals(0xd834, "abc\ud834\udf06def".codePointBefore(4))
    assertEquals(0x64, "abc\ud834\udf06def".codePointBefore(6))
    assertEquals('f'.toInt, "abc\ud834\udf06def".codePointBefore(8))
    assertEquals(0x1d306, "\ud834\udf06def".codePointBefore(2))
    assertEquals(0xd834, "\ud834\udf06def".codePointBefore(1))
    assertEquals(0xd834, "\ud834abc".codePointBefore(1))
    assertEquals(0xdf06, "\udf06abc".codePointBefore(1))
  }

  @Test def codePointBeforeIndexOutOfBounds(): Unit = {
    assumeTrue("Assuming compliant StringIndexOutOfBounds",
        hasCompliantStringIndexOutOfBounds)

    assertThrows(classOf[StringIndexOutOfBoundsException],
        "abc\ud834\udf06def".codePointBefore(-5))
    assertThrows(classOf[StringIndexOutOfBoundsException],
        "abc\ud834\udf06def".codePointBefore(0))
    assertThrows(classOf[StringIndexOutOfBoundsException],
        "abc\ud834\udf06def".codePointBefore(9))
    assertThrows(classOf[StringIndexOutOfBoundsException],
        "abc\ud834\udf06def".codePointBefore(15))
  }

  @Test def codePointCount(): Unit = {
    val s = "abc\uD834\uDF06de\uD834\uDF06fgh\uD834ij\uDF06\uD834kl\uDF06"
    assertEquals(18, s.codePointCount(0, s.length))
    assertEquals(1, s.codePointCount(3, 5))
    assertEquals(1, s.codePointCount(2, 3))
    assertEquals(2, s.codePointCount(2, 4))
    assertEquals(2, s.codePointCount(2, 5))
    assertEquals(3, s.codePointCount(2, 6))
    assertEquals(5, s.codePointCount(12, 17))
    assertEquals(2, s.codePointCount(8, 10))
    assertEquals(2, s.codePointCount(7, 10))
    assertEquals(0, s.codePointCount(7, 7))
    assertEquals(1, s.codePointCount(s.length - 1, s.length))
    assertEquals(0, s.codePointCount(s.length - 1, s.length - 1))
    assertEquals(0, s.codePointCount(s.length, s.length))

    assertThrows(classOf[IndexOutOfBoundsException], s.codePointCount(-3, 0))
    assertThrows(classOf[IndexOutOfBoundsException], s.codePointCount(-3, 4))
    assertThrows(classOf[IndexOutOfBoundsException], s.codePointCount(6, 2))
    assertThrows(classOf[IndexOutOfBoundsException], s.codePointCount(10, 30))
    assertThrows(classOf[IndexOutOfBoundsException], s.codePointCount(10, 0))
  }

  @Test def offsetByCodePoints(): Unit = {
    val s = "abc\uD834\uDF06de\uD834\uDF06fgh\uD834ij\uDF06\uD834kl\uDF06"

    assertEquals(s.length, s.offsetByCodePoints(0, 18))
    assertEquals(5, s.offsetByCodePoints(3, 1))
    assertEquals(3, s.offsetByCodePoints(2, 1))
    assertEquals(5, s.offsetByCodePoints(2, 2))
    assertEquals(6, s.offsetByCodePoints(2, 3))
    assertEquals(17, s.offsetByCodePoints(12, 5))
    assertEquals(10, s.offsetByCodePoints(8, 2))
    assertEquals(10, s.offsetByCodePoints(7, 2))
    assertEquals(7, s.offsetByCodePoints(7, 0))
    assertEquals(s.length, s.offsetByCodePoints(s.length - 1, 1))
    assertEquals(s.length - 1, s.offsetByCodePoints(s.length - 1, 0))
    assertEquals(s.length, s.offsetByCodePoints(s.length, 0))

    assertThrows(classOf[IndexOutOfBoundsException], s.offsetByCodePoints(-3, 4))
    assertThrows(classOf[IndexOutOfBoundsException], s.offsetByCodePoints(6, 18))
    assertThrows(classOf[IndexOutOfBoundsException], s.offsetByCodePoints(30, 2))
  }

  @Test def offsetByCodePointsBackwards(): Unit = {
    val s = "abc\uD834\uDF06de\uD834\uDF06fgh\uD834ij\uDF06\uD834kl\uDF06"

    assertEquals(0, s.offsetByCodePoints(s.length, -18))
    assertEquals(3, s.offsetByCodePoints(5, -1))
    assertEquals(2, s.offsetByCodePoints(3, -1))
    assertEquals(2, s.offsetByCodePoints(4, -2))
    assertEquals(2, s.offsetByCodePoints(5, -2))
    assertEquals(2, s.offsetByCodePoints(6, -3))
    assertEquals(12, s.offsetByCodePoints(17, -5))
    assertEquals(7, s.offsetByCodePoints(10, -2))
    assertEquals(7, s.offsetByCodePoints(7, -0))
    assertEquals(s.length - 1, s.offsetByCodePoints(s.length, -1))
    assertEquals(s.length - 1, s.offsetByCodePoints(s.length - 1, -0))
    assertEquals(s.length, s.offsetByCodePoints(s.length, -0))

    assertThrows(classOf[IndexOutOfBoundsException], s.offsetByCodePoints(-3, -4))
    assertThrows(classOf[IndexOutOfBoundsException], s.offsetByCodePoints(6, -18))
    assertThrows(classOf[IndexOutOfBoundsException], s.offsetByCodePoints(30, -2))
  }

  @Test def substringBegin(): Unit = {
    assertEquals("", "".substring(0))
    assertEquals("", "foo".substring(3))
    assertEquals("", "hello".substring(5))
    assertEquals("lo", "hello".substring(3))
    assertEquals("baz", "foo bar baz".substring(8))
    assertEquals("foo bar baz", "foo bar baz".substring(0))
  }

  @Test def substringBeginIndexOutOfBounds(): Unit = {
    assumeTrue("Assuming compliant StringIndexOutOfBounds",
        hasCompliantStringIndexOutOfBounds)

    assertThrows(classOf[StringIndexOutOfBoundsException],
        "foo".substring(-1))
    assertThrows(classOf[StringIndexOutOfBoundsException],
        "foo".substring(4))
    assertThrows(classOf[StringIndexOutOfBoundsException],
        "foo".substring(15))

    assertThrows(classOf[StringIndexOutOfBoundsException],
        "".substring(-1))
    assertThrows(classOf[StringIndexOutOfBoundsException],
        "".substring(1))
  }

  @Test def substringBeginEnd(): Unit = {
    assertEquals("", "".substring(0, 0))
    assertEquals("", "foo".substring(3, 3))
    assertEquals("", "hello".substring(3, 3))
    assertEquals("lo", "hello".substring(3, 5))
    assertEquals("bar", "foo bar baz".substring(4, 7))
    assertEquals("foo bar baz", "foo bar baz".substring(0, 11))
    assertEquals("foo bar", "foo bar baz".substring(0, 7))
  }

  @Test def substringBeginEndIndexOutOfBounds(): Unit = {
    assumeTrue("Assuming compliant StringIndexOutOfBounds",
        hasCompliantStringIndexOutOfBounds)

    assertThrows(classOf[StringIndexOutOfBoundsException],
        "foo".substring(-1, 1))
    assertThrows(classOf[StringIndexOutOfBoundsException],
        "foo".substring(4, 4))
    assertThrows(classOf[StringIndexOutOfBoundsException],
        "foo".substring(1, 4))
    assertThrows(classOf[StringIndexOutOfBoundsException],
        "foo".substring(-1, 4))

    assertThrows(classOf[StringIndexOutOfBoundsException],
        "foo".substring(2, 1))

    assertThrows(classOf[StringIndexOutOfBoundsException],
        "".substring(-1, -1))
    assertThrows(classOf[StringIndexOutOfBoundsException],
        "".substring(1, 1))
  }

  @Test def subSequence(): Unit = {
    assertEquals("Scala", "Scala.js".subSequence(0, 5))
    assertEquals("js", "Scala.js".subSequence(6, 8))
    assertEquals("la", "Scala.js".subSequence(3, 5))
    assertEquals("", "Scala.js".subSequence(3, 3))
  }

  @Test def subSequenceIndexOutOfBounds(): Unit = {
    assumeTrue("Assuming compliant StringIndexOutOfBounds",
        hasCompliantStringIndexOutOfBounds)

    assertThrows(classOf[StringIndexOutOfBoundsException],
        "foo".subSequence(-1, 1))
    assertThrows(classOf[StringIndexOutOfBoundsException],
        "foo".subSequence(4, 4))
    assertThrows(classOf[StringIndexOutOfBoundsException],
        "foo".subSequence(1, 4))
    assertThrows(classOf[StringIndexOutOfBoundsException],
        "foo".subSequence(-1, 4))

    assertThrows(classOf[StringIndexOutOfBoundsException],
        "foo".subSequence(2, 1))

    assertThrows(classOf[StringIndexOutOfBoundsException],
        "".subSequence(-1, -1))
    assertThrows(classOf[StringIndexOutOfBoundsException],
        "".subSequence(1, 1))
  }

  @Test def replaceChar(): Unit = {
    assertEquals("Scblb.js", "Scala.js".replace('a', 'b'))
    assertEquals("bb", "aa".replace('a', 'b')) // #25
    assertEquals("foo", "foo".replace('o', 'o'))
    assertEquals("foo", "foo".replace('p', 'r'))

    // can tear surrogate pairs
    assertEquals("f\udd1e", "\ud834\udd1e".replace('\ud834', 'f'))
  }

  @Test def replaceString(): Unit = {
    assertEquals("Scala", "Scala.js".replace(".js", ""))
    assertEquals("Scala.js", "Scala.js".replace("JS", ""))
    assertEquals("bb", "aa".replace("a", "b"))
    assertEquals("-a-b-c-d-e-", "abcde".replace("", "-"))
    assertEquals("foo", "".replace("", "foo"))
    assertEquals("foo", "foo".replace("", ""))
    assertEquals("ba", "aaa".replace("aa", "b"))
    assertEquals("babar", "babar".replace("ba", "ba"))

    // can tear surrogate pairs
    assertEquals("foo\udd1e", "\ud834\udd1e".replace("\ud834", "foo"))
    assertEquals("foo\ud834foo\udd1efoo", "\ud834\udd1e".replace("", "foo"))
  }

  @Test def matches(): Unit = linkTimeIf(moduleKind == WasmModule) {
    assumeFalse("TODO: String.matches(regex) for WasmModule", true)
  } {
    assertTrue("Scala.js".matches(".*js"))
    assertFalse("Scala.js".matches(".*JS"))
  }

  @Test def split(): Unit = linkTimeIf(moduleKind == WasmModule) {
    assumeFalse("TODO: String.split(regex) for WasmModule", true)
  } {
    assertArrayEquals(Array[AnyRef]("Sc", "l", ".js"), erased("Scala.js".split("a")))
    assertArrayEquals(Array[AnyRef]("a", "s", "d", "f"), erased("asdf".split("")))
    assertArrayEquals(Array[AnyRef]("a", "s", "d", "f", ""), erased("asdf".split("", -1)))
  }

  @Test def splitWithCharAsArgument(): Unit = linkTimeIf(moduleKind == WasmModule) {
    assumeFalse("TODO: StringOps.split(char) for WasmModule", true)
  } {
    assertArrayEquals(Array[AnyRef]("Scala", "js"), erased("Scala.js".split('.')))
    for (i <- 0 to 32) {
      val c = i.toChar
      assertArrayEquals(Array[AnyRef]("blah", "blah", "blah", "blah"),
          erased(s"blah${c}blah${c}blah${c}blah".split(c)))
    }
  }

  @Test def startsWithPrefixToffset_Issue1603(): Unit = {
    assertTrue("Scala.js".startsWith("ala", 2))
    assertTrue("Scala.js".startsWith("Scal", 0))

    assertTrue("Scala.js".startsWith("", 3))
    assertTrue("Scala.js".startsWith("", 0))
    assertTrue("Scala.js".startsWith("", 8))

    assertFalse("Scala.js".startsWith("ala", 0))
    assertFalse("Scala.js".startsWith("Scal", 2))

    assertFalse("Scala.js".startsWith("Sc", -1))
    assertFalse("Scala.js".startsWith(".js", 10))
    assertFalse("Scala.js".startsWith("", -1))
    assertFalse("Scala.js".startsWith("", 9))

    // When the offset is within bounds, a null prefix causes an NPE
    assertThrowsNPEIfCompliant("Scala.js".startsWith(null, 0))
    assertThrowsNPEIfCompliant("Scala.js".startsWith(null, 2))
    assertThrowsNPEIfCompliant("Scala.js".startsWith(null, 8))

    /* But if the offset is out of bounds, the result is not clearly specified,
     * and the JVM is inconsistent.
     * Our chosen semantics is to be maximally tolerant, to delay UB until
     * there is no other choice. We test that behavior.
     */
    if (!executingInJVM) {
      assertFalse("Scala.js".startsWith(null, -1))
      assertFalse("Scala.js".startsWith(null, 9))
      assertFalse("Scala.js".startsWith(null, 50))
    }
  }

  @Test def toCharArray(): Unit =
    assertEquals('.', "Scala.js".toCharArray()(5))

  @Test def hashCodeTest(): Unit = {
    assertEquals(-1395193631, "a`jkxzcbfaslkjfbkj,289oinkasdf".hashCode())
    assertEquals(44878, "-34".hashCode())
    assertEquals(0, "".hashCode())
  }

  @Test def getChars(): Unit = {
    val trg = new Array[Char](10)
    "asdf_foo".getChars(2, 6, trg, 3)
    val exp = Array(0, 0, 0, 'd', 'f', '_', 'f', 0, 0, 0)

    for ((i, e) <- trg zip exp) {
      assertEquals(e, i.toInt)
    }
  }

  @Test def concat(): Unit =
    assertEquals("asdffdsa", "asdf".concat("fdsa"))

  @Test def constructors(): Unit = {
    val charArray =
      Array('a', 'b', 'c', 'd', '\uD834', '\uDF06', 'e', 'f', 'g', 'h', 'i')
    val codePointArray =
      Array(65, 0x1d306, 67, 68, 0xd834, 69, 72, 0xdf06)

    assertEquals("", new String())
    assertEquals("abcd\uD834\uDF06efghi", new String(charArray))
    assertEquals("d\uD834\uDF06ef", new String(charArray, 3, 5))
    assertEquals("\uD834\uDF06CD\uD834E", new String(codePointArray, 1, 5))
    assertEquals("foo", new String("foo"))
    assertEquals("buffer-foo", new String(new StringBuffer("buffer-foo")))
    assertEquals(new String(new java.lang.StringBuilder("builder-foo")), "builder-foo")
  }

  @Test def format(): Unit = {
    assertEquals("5", String.format("%d", new Integer(5)))
    assertEquals("00005", String.format("%05d", new Integer(5)))
    assertEquals("0x005", String.format("%0#5x", new Integer(5)))
    assertEquals("  0x5", String.format("%#5x", new Integer(5)))
    assertEquals("  0X5", String.format("%#5X", new Integer(5)))
    assertEquals("  -10", String.format("%5d", new Integer(-10)))
    assertEquals("-0010", String.format("%05d", new Integer(-10)))
    assertEquals("fffffffd", String.format("%x", new Integer(-3)))
    if (!executingInJVM)
      assertEquals("fffffffc", String.format("%x", new java.lang.Byte(-4.toByte)))
  }

  @Test def getBytes(): Unit = {
    assertArrayEquals("hello-world".getBytes(Charset.forName("UTF-8")),
        Array[Byte](104, 101, 108, 108, 111, 45, 119, 111, 114, 108, 100))
    assertArrayEquals("ᚠᛇᚻ᛫ᛒᛦᚦ᛫ᚠᚱᚩᚠᚢᚱ᛫ᚠᛁᚱᚪ᛫ᚷᛖᚻᚹᛦᛚᚳᚢᛗ".getBytes(Charset.forName("UTF-16")),
        Array[Byte](-2, -1, 22, -96, 22, -57, 22, -69, 22, -21, 22, -46, 22, -26,
            22, -90, 22, -21, 22, -96, 22, -79, 22, -87, 22, -96, 22, -94, 22,
            -79, 22, -21, 22, -96, 22, -63, 22, -79, 22, -86, 22, -21, 22,
            -73, 22, -42, 22, -69, 22, -71, 22, -26, 22, -38, 22, -77, 22,
            -94, 22, -41))
  }

  @Test def regionMatches(): Unit = {
    // (these constant names have been crafted to have the same length)
    val EqNever = 0 // never equal
    val EqCaseI = 1 // equal if Case-Insensitive
    val EqCaseS = 2 // equal even if Case-Sensitive

    @noinline
    def test(expected: Int, str: String,
        toffset: Int, other: String, ooffset: Int, len: Int): Unit = {
      val msg = s""""$str", $toffset, "$other", $ooffset, $len"""
      val expectedCaseS = expected == EqCaseS
      val expectedCaseI = expected != EqNever
      assertEquals(msg, expectedCaseS, str.regionMatches(toffset, other, ooffset, len))
      assertEquals(msg, expectedCaseS, str.regionMatches(false, toffset, other, ooffset, len))
      assertEquals(msg, expectedCaseI, str.regionMatches(true, toffset, other, ooffset, len))
    }

    /* First, some tests ported from
     * https://github.com/gwtproject/gwt/blob/master/user/test/com/google/gwt/emultest/java/lang/StringTest.java
     */

    test(EqCaseS, "abcdef", 1, "bcd", 0, 3)
    test(EqCaseS, "abcdef", 1, "bcdx", 0, 3)
    test(EqNever, "abcdef", 1, "bcdx", 0, 4)
    test(EqNever, "abcdef", 1, "bcdx", 1, 3)
    test(EqCaseI, "abcdef", 0, "XAbCd", 1, 4)
    test(EqCaseI, "abcdef", 1, "BcD", 0, 3)
    test(EqCaseI, "abcdef", 1, "bCdx", 0, 3)
    test(EqNever, "abcdef", 1, "bCdx", 0, 4)
    test(EqNever, "abcdef", 1, "bCdx", 1, 3)
    test(EqCaseI, "abcdef", 0, "xaBcd", 1, 4)

    test(EqCaseI, "ABCDEF", 0, "XAbCd", 1, 4)
    test(EqCaseI, "ABCDEF", 1, "BcD", 0, 3)
    test(EqCaseI, "ABCDEF", 1, "bCdx", 0, 3)
    test(EqNever, "ABCDEF", 1, "bCdx", 0, 4)
    test(EqNever, "ABCDEF", 1, "bCdx", 1, 3)
    test(EqCaseI, "ABCDEF", 0, "xaBcd", 1, 4)

    // Case-insensitivy takes Unicode into account

    test(EqCaseI, "ghij", 1, "PrHİK", 2, 2)
    test(EqCaseI, "ghij", 1, "PrHıK", 2, 2)
    test(EqCaseS, "Ghij", 0, "aGrHİK", 1, 1)

    // #5283 Case folding is done by code point

    /* Letters from the Warang Citi script.
     * "𑢹𑣗𑣁𑣜𑣊 𑣏𑣂𑣕𑣂" is the native name for "Warang Citi"
     * Note that indices are expressed in chars, not in code points.
     * For example, the chars [2:6) represent the code points [1:3) in these tests.
     */

    // "𑢹𑣗𑣁𑣜𑣊"[0:4) <-> "𑣙𑣗𑣁𑣜𑢹"[0:4) equal only if case-insensitive
    test(
        EqCaseI,
        "\ud806\udcb9\ud806\udcd7\ud806\udcc1\ud806\udcdc\ud806\udcca", 0,
        "\ud806\udcd9\ud806\udcd7\ud806\udcc1\ud806\udcdc\ud806\udcca", 0, 4)

    // "𑢹𑣗𑣁𑣜𑣊"[2:6) <-> "𑣙𑣗𑣁𑣜𑢹"[2:6) always equal
    test(
        EqCaseS,
        "\ud806\udcb9\ud806\udcd7\ud806\udcc1\ud806\udcdc\ud806\udcca", 2,
        "\ud806\udcd9\ud806\udcd7\ud806\udcc1\ud806\udcdc\ud806\udcca", 2, 4)

    /* If len is negative, you must return true in some cases. See
     * http://docs.oracle.com/javase/8/docs/api/java/lang/String.html#regionMatches-boolean-int-java.lang.String-int-int-
     */

    // four cases that are false, irrelevant of sign of len nor the value of the other string
    test(EqNever, "abcdef", -1, "abcdef", 0, -4)
    test(EqNever, "abcdef", 0, "abcdef", -1, -4)
    test(EqNever, "abcdef", 100, "abcdef", 0, -4)
    test(EqNever, "abcdef", 0, "abcdef", 100, -4)

    // offset + len > length
    test(EqNever, "abcdef", 3, "defg", 0, 4) // on receiver string
    test(EqNever, "abcdef", 3, "abcde", 3, 3) // on other string
    test(EqNever, "abcdef", Int.MaxValue, "ab", 0, 1) // #4878 overflow, large toffset
    test(EqNever, "abcdef", 0, "ab", Int.MaxValue, 1) // #4878 overflow, large ooffset
    test(EqNever, "abcdef", 1, "ab", 1, Int.MaxValue) // #4878 overflow, large len
    test(EqNever, "abcdef", 3, "defg", 0, 4) // on receiver string
    test(EqNever, "abcdef", 3, "abcde", 3, 3) // on other string
    test(EqNever, "abcdef", Int.MaxValue, "ab", 0, 1) // #4878 overflow, large toffset
    test(EqNever, "abcdef", 0, "ab", Int.MaxValue, 1) // #4878 overflow, large ooffset
    test(EqNever, "abcdef", 1, "ab", 1, Int.MaxValue) // #4878 overflow, large len

    // the strange cases that are true
    test(EqCaseS, "abcdef", 0, "abcdef", 0, -4)
    test(EqCaseS, "abcdef", 1, "bcdx", 0, -4)
    test(EqCaseS, "abcdef", 1, "bcdx", 1, -3)
    test(EqCaseS, "abcdef", 1, "bCdx", 0, -4)
    test(EqCaseS, "abcdef", 1, "bCdx", 1, -3)
    test(EqCaseS, "ABCDEF", 1, "bCdx", 0, -4)
    test(EqCaseS, "ABCDEF", 1, "bCdx", 1, -3)
  }

  @Test def trim(): Unit = {
    // Char values <= ' ' are trimmed
    for (c <- '\u0000' to '\u0020') {
      // on the left
      assertEquals(c.toInt.toString, s"foo${c}bar", s"${c} foo${c}bar".trim())
      // on the right
      assertEquals(c.toInt.toString, s"foo${c}bar", s"foo${c}bar\n${c}".trim())
      // on both sides
      assertEquals(c.toInt.toString, s"foo${c}bar", s"${c} foo${c}bar\n${c}".trim())
    }

    // Char values > ' ' are not trimmed, even Unicode Whitespace characters
    for (c <- '\u0021' to Char.MaxValue)
      assertEquals(c.toInt.toString, s"${c}foo${c}bar${c}", s"${c}foo${c}bar${c}")

    // Potential corner cases
    assertEquals("", "".trim())
    assertEquals("", " \n\r".trim())
    assertEquals("foo bar", "foo bar".trim())
  }

  @Test def createFromLargeCharArray_Issue2553(): Unit = {
    val largeCharArray =
      (1 to 100000).toArray.flatMap(_ => Array('a', 'b', 'c', 'd', 'e', 'f'))
    val str = new String(largeCharArray)

    assertEquals(600000, str.length)

    for (i <- 0 until str.length)
      assertEquals(('a' + i % 6).toChar, str.charAt(i))
  }

  @Test def createFromSmallCharArray(): Unit = {
    val chars = Array('a', 'b', '\uD834', '\uDD1E', 'e', 'f', 'g', 'h', 'i', 'j', 'k', 'l')
    for {
      offset <- 0 to 2
      count <- 0 to 10
    } {
      val str = new String(chars, offset, count)
      assertEquals(count, str.length())
      for (i <- 0 until count)
        assertEquals(chars(offset + i), str.charAt(i))
    }
  }

  @Test def createFromCharArrayAroundSliceEdges(): Unit = {
    // lengths on and next to multiples of 4096, from offset 0 and from 1
    val chars = Array.tabulate(8200)(i => ('a' + i % 26).toChar)
    for {
      count <- List(4095, 4096, 4097, 8191, 8192, 8193)
      offset <- 0 to 1
    } {
      val str = new String(chars, offset, count)
      assertEquals(count, str.length())
      for (i <- 0 until count)
        assertEquals(chars(offset + i), str.charAt(i))
    }
  }

  @Test def createFromLargeCharArrayWithOffsetAndCount(): Unit = {
    // every UTF-16 code unit, lone surrogates included, more than once
    val largeCharArray = Array.tabulate(150000)(i => (i % 65536).toChar)
    val offset = 4000
    val count = 140000
    val str = new String(largeCharArray, offset, count)

    assertEquals(count, str.length())

    for (i <- 0 until count)
      assertEquals(largeCharArray(offset + i), str.charAt(i))
  }

  @Test def createFromLargeCodePointArray_Issue2553(): Unit = {
    val largeCodePointArray =
      (1 to 100000).toArray.flatMap(_ => Array[Int]('a', 'b', 'c', 'd', 'e', 'f'))
    val str = new String(largeCodePointArray, 0, largeCodePointArray.length)

    assertEquals(600000, str.length)

    for (i <- 0 until str.length)
      assertEquals(('a' + i % 6).toChar, str.charAt(i))
  }

  private def appendCodePoints(codePoints: Array[Int], offset: Int, count: Int): String = {
    val builder = new java.lang.StringBuilder
    for (i <- offset until offset + count)
      builder.appendCodePoint(codePoints(i))
    builder.toString()
  }

  @Test def createFromSmallCodePointArray(): Unit = {
    val codePoints = Array(0x61, 0x1f600, 0xffff, 0x10000, 0xd834, 0xdd1e, 0x10ffff, 0, 0x65, 0x66,
        0x1d11e, 0x67, 0x68)
    for {
      offset <- 0 to 2
      count <- 0 to 10
    } {
      assertEquals(appendCodePoints(codePoints, offset, count),
          new String(codePoints, offset, count))
    }
  }

  @Test def createFromCodePointArrayAroundSliceEdges(): Unit = {
    // lengths on and next to multiples of 4096, from offset 0 and from 1,
    // with code points outside the BMP around the edges
    val codePoints = Array.tabulate(8200) { i =>
      if (i % 7 == 0 || (i % 4096) >= 4094) 0x1f600 + i % 80
      else 'a' + i % 26
    }
    for {
      count <- List(4095, 4096, 4097, 8191, 8192, 8193)
      offset <- 0 to 1
    } {
      assertEquals(appendCodePoints(codePoints, offset, count),
          new String(codePoints, offset, count))
    }
  }

  @Test def createFromLargeCodePointArrayWithOffsetAndCount(): Unit = {
    // every code point, lone surrogates included
    val codePoints = Array.tabulate(Character.MAX_CODE_POINT + 1)(i => i)
    val offset = 1000
    val count = codePoints.length - 2000
    assertEquals(appendCodePoints(codePoints, offset, count),
        new String(codePoints, offset, count))
  }

  @Test def createFromCodePointArrayWithInvalidCodePoint(): Unit = {
    for {
      count <- List(1, 3, 8, 9, 5000)
      index <- List(0, count - 1)
      invalid <- List(-1, Character.MAX_CODE_POINT + 1, Int.MinValue)
    } {
      val codePoints = Array.fill(count + 2)(0x61)
      codePoints(1 + index) = invalid
      assertThrows(classOf[IllegalArgumentException], new String(codePoints, 1, count))
    }
  }

  @Test def stringCaseInsensitiveOrdering(): Unit = {
    def compare(s1: String, s2: String): Int =
      String.CASE_INSENSITIVE_ORDER.compare(s1, s2)

    assertEquals(0, compare("a", "a"))
    assertEquals(0, compare("a", "A"))
    assertEquals(0, compare("A", "a"))
    assertEquals(0, compare("Scala.JS", "Scala.js"))
    assertTrue(compare("Scala.JS", "scala") > 0)
    assertEquals(0, compare("åløb", "ÅLØB"))
    assertTrue(compare("Java", "Scala") < 0)
  }

  @Test def repeat(): Unit = {
    assertThrows(classOf[IllegalArgumentException], "".repeat(-1))
    assertTrue("".repeat(0) == "")
    assertTrue("".repeat(1) == "")
    assertTrue("".repeat(100) == "")

    val str = "a_"
    assertThrows(classOf[IllegalArgumentException], str.repeat(-1))
    assertTrue(str.repeat(0) == "")
    assertTrue(str.repeat(1) == "a_")
    assertTrue(str.repeat(3) == "a_a_a_")
    assertTrue(str.repeat(10) == List.fill(10)(str).mkString(""))
    assertTrue(str.repeat(100) == List.fill(100)(str).mkString(""))
    assertTrue(str.repeat(1000) == List.fill(1000)(str).mkString(""))
  }

  @Test def strip(): Unit = {
    assertEquals("", "".strip())
    assertEquals("", " ".strip())
    assertEquals("", "  ".strip())
    assertEquals("", "   ".strip())
    assertEquals("", (" " * 1000).strip())
    assertEquals("\u0394", "\u0394".strip())
    assertEquals("a", "a ".strip())
    assertEquals("a", " a".strip())
    assertEquals("a", " a ".strip())
    assertEquals("a", "  a ".strip())
    assertEquals("a", " a  ".strip())
    assertEquals("a", "  a  ".strip())
    assertEquals("a b", " a b ".strip())
    assertEquals("a  b", " a  b ".strip())
    assertEquals("a_", "a_".strip())
    assertEquals("a_", " a_".strip())
    assertEquals("a_", " a_ ".strip())
    assertEquals("a_", " a_ ".strip())

    assertEquals("A", "\u2028 A \u2028".strip())
    assertEquals("A", "\u2029 A \u2029".strip())
    assertEquals("A", "\u2004 A \u2004".strip())
    assertEquals("A", "\u200A A \u200A".strip())
    assertEquals("A", "\u3000 A \u3000".strip())
    assertEquals("A", "\u200A \u3000 A \u2028 \u2029 \u2004 ".strip())
  }

  @Test def stripLeading(): Unit = {
    assertEquals("", "".stripLeading())
    assertEquals("", " ".stripLeading())
    assertEquals("", "  ".stripLeading())
    assertEquals("", "   ".stripLeading())
    assertEquals("", (" " * 1000).stripLeading())
    assertEquals("\u0394", "\u0394".stripLeading())
    assertEquals("a ", "a ".stripLeading())
    assertEquals("a", " a".stripLeading())
    assertEquals("a ", " a ".stripLeading())
    assertEquals("a ", "  a ".stripLeading())
    assertEquals("a  ", " a  ".stripLeading())
    assertEquals("a  ", "  a  ".stripLeading())
    assertEquals("a b ", " a b ".stripLeading())
    assertEquals("a  b ", " a  b ".stripLeading())
    assertEquals("a_", "a_".stripLeading())
    assertEquals("a_", " a_".stripLeading())
    assertEquals("a_ ", " a_ ".stripLeading())
    assertEquals("a_ ", " a_ ".stripLeading())
    assertEquals("A", " \t\n\r\f\u001C\u001D\u001E\u001FA".stripLeading())

    assertEquals("A ", "\u2028 A ".stripLeading())
    assertEquals("A ", "\u2029 A ".stripLeading())
    assertEquals("A ", "\u2004 A ".stripLeading())
    assertEquals("A ", "\u200A A ".stripLeading())
    assertEquals("A ", "\u3000 A ".stripLeading())
    assertEquals("A ", "\u2028 \u2029 \u2004 \u200A \u3000 A ".stripLeading())
  }

  @Test def stripTrailing(): Unit = {
    assertEquals("", "".stripTrailing())
    assertEquals("", " ".stripTrailing())
    assertEquals("", "  ".stripTrailing())
    assertEquals("", "   ".stripTrailing())
    assertEquals("", (" " * 1000).stripTrailing())
    assertEquals("\u0394", "\u0394".stripTrailing())
    assertEquals("a", "a ".stripTrailing())
    assertEquals(" a", " a".stripTrailing())
    assertEquals(" a", " a ".stripTrailing())
    assertEquals("  a", "  a ".stripTrailing())
    assertEquals(" a", " a  ".stripTrailing())
    assertEquals("  a", "  a  ".stripTrailing())
    assertEquals(" a b", " a b ".stripTrailing())
    assertEquals(" a  b", " a  b ".stripTrailing())
    assertEquals("a_", "a_".stripTrailing())
    assertEquals(" a_", " a_".stripTrailing())
    assertEquals(" a_", " a_ ".stripTrailing())
    assertEquals(" a_", " a_ ".stripTrailing())
    assertEquals("A", "A \t\n\r\f\u001C\u001D\u001E\u001F".stripTrailing())

    assertEquals(" A", " A \u2028".stripTrailing())
    assertEquals(" A", " A \u2029".stripTrailing())
    assertEquals(" A", " A \u2004".stripTrailing())
    assertEquals(" A", " A \u200A".stripTrailing())
    assertEquals(" A", " A \u3000".stripTrailing())
    assertEquals(" A", " A \u2028 \u2029 \u2004 \u200A \u3000".stripTrailing())
  }

  @Test def isBlank(): Unit = {
    assertFalse("a".isBlank())
    assertFalse(" a".isBlank())
    assertFalse("\u00A0".isBlank())
    assertFalse("\u2007".isBlank())
    assertFalse("\u202F".isBlank())

    // from unicode: "Separator: Space, Line, Paragraph"
    assertTrue("\u2028".isBlank())
    assertTrue("\u2029".isBlank())
    assertTrue("\u2004".isBlank())
    assertTrue("\u200A".isBlank())
    assertTrue("\u3000".isBlank())
    assertTrue("\u2028 \u2029 \u2004 \u200A \u3000".isBlank())

    assertTrue("\t".isBlank())
    assertTrue("\n".isBlank())
    assertTrue("\u000B".isBlank())
    assertTrue("\f".isBlank())
    assertTrue("\r".isBlank())
    assertTrue("\u001C".isBlank())
    assertTrue("\u001D".isBlank())
    assertTrue("\u001E".isBlank())
    assertTrue("\u001F".isBlank())
    assertTrue("".isBlank())
    assertTrue(" ".isBlank())
    assertTrue("  ".isBlank())
    assertTrue(" \t\n\r\f\u001C\u001D\u001E\u001F".isBlank())
    assertTrue((" " * 1000).isBlank())
  }

  @Test def indent(): Unit = {
    assertEquals("", "".indent(1))
    assertEquals("", "".indent(0))
    assertEquals("", "".indent(-1))
    assertEquals(" \n", "\n".indent(1))
    assertEquals("\n", "\n".indent(0))
    assertEquals("\n", "\n".indent(-1))

    // indent adds the extra new line due to JDK normalization requirements
    assertEquals("  abc\n", "abc".indent(2))
    assertEquals(" abc\n", "abc".indent(1))
    assertEquals("abc\n", "abc".indent(0))
    assertEquals("abc\n", "abc".indent(-1))
    assertEquals("abc\n", "abc".indent(-2))
    assertEquals("     a\n       b\n", "a\n  b\n".indent(5))
    assertEquals("a\n  b\n", "a\n  b\n".indent(0))
    assertEquals("a\nb\n", "a\n  b\n".indent(-5))
    assertEquals("      \n", "      ".indent(0))
    assertEquals("            \n", "      ".indent(6))
    assertEquals("\n", "      ".indent(-6))
    assertEquals(" \n", "   ".indent(-2))
    assertEquals("  \n", "        ".indent(-6))

    assertEquals("  a\n  \n  c\n", "a\n\nc".indent(2))
    assertEquals("  abc\n  def\n", "abc\ndef".indent(2))
    assertEquals("  abc\n  def\n  \n  \n  \n  a\n", "abc\ndef\n\n\n\na".indent(2))

    assertEquals(" \n  \n", "\n \n".indent(1))
    assertEquals("  \n  \n  \n", " \n \n ".indent(1))
    assertEquals(" \n \n \n \n", "\n\n\n\n".indent(1))
    assertEquals(" 0\n A\n B\n C\n D\n", "0\r\nA\r\nB\r\nC\r\nD".indent(1))
    assertEquals(" 0\n A\n B\n C\n D\n", "0\rA\rB\rC\rD".indent(1))

    assertEquals("  \n  \n  \n", "\r\r\n\n".indent(2))
    assertEquals("  \n  \n  \n  \n", "\r\r\r\r".indent(2))
    assertEquals("  \n  \n", "\r\n\r\n".indent(2))
    assertEquals("\n\n\n", "\r\n\n\n".indent(-1))
    assertEquals("\n\n\n", "\r\n\n\n".indent(0))

    // non-U+0020 WS
    assertEquals(
        "  \u2028 \u2029 \u2004 \u200a \u3000 \n", "\u2028 \u2029 \u2004 \u200A \u3000 ".indent(2))
    assertEquals("\u2029 \u2004 \u200A \u3000 \n", "\u2028 \u2029 \u2004 \u200A \u3000 ".indent(-2))
    assertEquals(
        "\u2028 \u2029 \u2004 \u200A \u3000 \n", "\u2028 \u2029 \u2004 \u200A \u3000 ".indent(0))

  }

  @Test def transform(): Unit = {
    assertEquals("", "".transform(x => x))
    assertEquals("abcabc", "abc".transform(_ * 2))
    assertEquals("bar", "foo".transform(_ => "bar"))
  }

  @Test def stripIndent(): Unit = {
    // single line indents
    assertEquals("", "".stripIndent())
    assertEquals("", " ".stripIndent())
    assertEquals("-", "-".stripIndent())
    assertEquals("-", " -".stripIndent())
    assertEquals("-", "   -".stripIndent())
    assertEquals("-", "   -   ".stripIndent())
    assertEquals("", "  ".stripIndent())

    // new line normalization
    assertEquals("\n", "\n".stripIndent())
    assertEquals("\n", " \n".stripIndent())
    assertEquals("\n", " \n ".stripIndent())
    assertEquals("\n\n", "\n\n".stripIndent())
    assertEquals("\n\n\n", "\n\n\n".stripIndent())
    assertEquals("\n\n", "\n  \n".stripIndent())
    assertEquals("  A\n  B\n\n", "  A\n  B\r \n".stripIndent())
    assertEquals("  A\n  B\n", "  A\n  B\r\n".stripIndent())
    assertEquals("  A\n  B\n", "  A\n  B\n".stripIndent())
    assertEquals("A\nB", "  A\n  B".stripIndent())
    assertEquals("\n\n", "\n  \n    ".stripIndent())
    assertEquals("\n  A\n  B\n", "  \n  A\n  B  \n".stripIndent())
    assertEquals("\nA\nB", "  \nA  \nB".stripIndent())
    assertEquals("A\nA\nB", "A  \nA  \nB".stripIndent())
    assertEquals("A\nA\nA\nA", "  A\n  A\n  A\n  A".stripIndent())
    assertEquals("A\nA\nA\nA", "  A\n  A\n  A\n  A ".stripIndent())
    assertEquals("__\nABC\n Ac\nA", "  __  \n  ABC  \n   Ac\n  A  ".stripIndent())

    // variable indents
    assertEquals("A\n B\n  C\n   D\n    E\n", "A\n B\n  C\n   D\n    E\n     ".stripIndent())
    assertEquals("    A\n   B\n  C\n   D\n    E\n", "    A\n   B\n  C\n   D\n    E\n".stripIndent())
    assertEquals("    A\nB\n\n", "    A\nB\n  \n".stripIndent())
    assertEquals("  A\n    B\n  C\n", "  A\n    B\n  C\n".stripIndent())

    // variable indents (no trailing new line)
    assertEquals("A\n B\n  C\n   D\n    E", "A\n B\n  C\n   D\n    E".stripIndent())
    assertEquals("  A\n B\nC\n D\n  E", "    A\n   B\n  C\n   D\n    E".stripIndent())
    assertEquals("    A\nB", "    A\nB".stripIndent())
    assertEquals("A\n  B\nC", "  A\n    B\n  C".stripIndent())

    // blank lines are replaced by the empty string (even if longer than the indent)
    assertEquals("A\n\nB", "  A\n          \n  B".stripIndent())
    assertEquals("A\n\nB", "A\n          \nB".stripIndent())

    // alternative WS and tabs
    assertEquals(
        "A\n\u2028B\n\u2028C\n\u2028\u2028D\n\u2028\u2028\u2028E",
        "A\n\u2028B\n\u2028C\u2028\n\u2028\u2028D\u2028\n\u2028\u2028\u2028E \u2028".stripIndent())
    assertEquals(
        "\u2028 A\n B\nC\n\n  E",
        "\u2029 \u2028 A\n   B\n\u3000 C \u2028\n \t\n \u2004  E".stripIndent())
    assertEquals("    A\nB", "    A\t\nB".stripIndent())
    assertEquals("\tA\n  B\nC", "\t\tA\t\n   B\n\tC".stripIndent())
    assertEquals("A\n B\nC", "\tA\n\t B\t\n\tC".stripIndent())

    // leading/trailing WS
    assertEquals("A\nB\n", " A\n B\n ".stripIndent())
    assertEquals("A\nB\n", " A\n B\n  ".stripIndent())
    assertEquals("  A\n  B\n", "  A\n  B\n".stripIndent())
    assertEquals(" A\n B\n", "  A\n  B\n ".stripIndent())
    assertEquals("A\nB\n", "  A\n  B\n  ".stripIndent())
    assertEquals("A\nB\n", "  A\n  B\n   ".stripIndent())
    assertEquals(" A\n B\n", "   A\n   B\n  ".stripIndent())

    assertEquals("\n", "    \n".stripIndent())
    assertEquals("\n", "   \n".stripIndent())
    assertEquals("\n", "  \n ".stripIndent())
    assertEquals("\n", " \n  ".stripIndent())
    assertEquals("\n", "\n   ".stripIndent())
    assertEquals("\n", " \n".stripIndent())
    assertEquals("\n", "  \n ".stripIndent())
    assertEquals("\n", "   \n  ".stripIndent())
    assertEquals("\n", "    \n   ".stripIndent())
    assertEquals("\n", "  \n".stripIndent())
    assertEquals("\n", "  \n ".stripIndent())
    assertEquals("\n", "  \n  ".stripIndent())
    assertEquals("\n", "  \n   ".stripIndent())
  }

  @Test def translateEscapes(): Unit = {

    // bad escapes
    assertThrows(classOf[IllegalArgumentException], "\\u2022".translateEscapes())
    assertThrows(classOf[IllegalArgumentException], """\z""".translateEscapes())
    assertThrows(classOf[IllegalArgumentException], """\_""".translateEscapes())
    assertThrows(classOf[IllegalArgumentException], """\999""".translateEscapes())
    assertThrows(classOf[IllegalArgumentException], """\""".translateEscapes())
    assertThrows(classOf[IllegalArgumentException], """\ """.translateEscapes())
    assertThrows(classOf[IllegalArgumentException], """ \""".translateEscapes())
    assertThrows(classOf[IllegalArgumentException], """\_\""".translateEscapes())
    assertThrows(classOf[IllegalArgumentException], """\n\""".translateEscapes())
    assertThrows(classOf[IllegalArgumentException], """foo\""".translateEscapes())

    def oct(s: String): Char = Integer.parseInt(s, 8).toChar

    // octals
    assertEquals(s"${oct("333")}", """\333""".translateEscapes())
    assertEquals(s"${oct("12")}", """\12""".translateEscapes())
    assertEquals(s"${oct("77")}", """\77""".translateEscapes())
    assertEquals(s"${oct("42")}", """\42""".translateEscapes())
    assertEquals(s"${oct("0")}", """\0""".translateEscapes())
    assertEquals(s"${oct("00")}", """\00""".translateEscapes())
    assertEquals(s"${oct("000")}", """\000""".translateEscapes())
    assertEquals(s" ${oct("333")}_${oct("333")} ", """ \333_\333 """.translateEscapes())
    assertEquals(s" ${oct("12")}_${oct("12")} ", """ \12_\12 """.translateEscapes())
    assertEquals(s" ${oct("77")}_${oct("77")} ", """ \77_\77 """.translateEscapes())
    assertEquals(s" ${oct("42")}_${oct("42")} ", """ \42_\42 """.translateEscapes())
    assertEquals(s" ${oct("0")}_${oct("0")} ", """ \0_\0 """.translateEscapes())
    assertEquals(s" ${oct("00")}_${oct("00")} ", """ \00_\00 """.translateEscapes())
    assertEquals(s" ${oct("000")}_${oct("000")} ", """ \000_\000 """.translateEscapes())
    assertEquals(s"\t${oct("12")}${oct("34")}${oct("56")}${oct("7")} 89",
        """\t\12\34\56\7 89""".translateEscapes())
    assertEquals(s" ${oct("111")}1 ", """ \1111 """.translateEscapes())
    assertEquals(s" ${oct("54")}11 ", """ \5411 """.translateEscapes())
    assertEquals(s" ${oct("1")}92 ", """ \192 """.translateEscapes())
    assertEquals(s" ${oct("12")}81 ", """ \1281 """.translateEscapes())

    // don't discard CR/LF if not preceded by \
    assertEquals("\r", "\r".translateEscapes())
    assertEquals("\n", "\n".translateEscapes())
    assertEquals("\r\n", "\r\n".translateEscapes())
    assertEquals(" \r \n ", " \r \n ".translateEscapes())
    assertEquals(" \r\n ", " \r\n ".translateEscapes())

    // do discard otherwise
    assertEquals("", "\\\n".translateEscapes())
    assertEquals("", "\\\r".translateEscapes())
    assertEquals("", "\\\r\n".translateEscapes())
    assertEquals("", "\\\n\\\n".translateEscapes())
    assertEquals("", "\\\r\\\n".translateEscapes())
    assertEquals(" ", "\\\n \\\n".translateEscapes())
    assertEquals("  ", " \\\n\\\n ".translateEscapes())
    assertEquals("   ", "   \\\n".translateEscapes())

    // expected should look syntactically equivalent to actual but in normal quotes
    assertEquals("", """""".translateEscapes())
    assertEquals(" ", """ """.translateEscapes())
    assertEquals("\u2022", """•""".translateEscapes())
    assertEquals("\t\n", """\t\n""".translateEscapes())
    assertEquals("\r\n", """\r\n""".translateEscapes())
    assertEquals("\n\n", """\n\n""".translateEscapes())
    assertEquals("\n\n\n\n0\n\n\n\n0\n\n\n\naaaa\n\n\\",
        """\n\n\n\n0\n\n\n\n0\n\n\n\naaaa\n\n\\""".translateEscapes())
    assertEquals("a\nb\nc\nd\ne\nf\t", """a\nb\nc\nd\ne\nf\t""".translateEscapes())
    assertEquals("\na", """\na""".translateEscapes())
    assertEquals("\na\n", """\na\n""".translateEscapes())
    assertEquals("a\n", """a\n""".translateEscapes())
    assertEquals("a\nb", """a\nb""".translateEscapes())
    assertEquals("a\nb\n", """a\nb\n""".translateEscapes())
    assertEquals("abcd", """abcd""".translateEscapes())
    assertEquals("\"\' \r\f\n\t\b\\\"\' \r\f\n\t\b\"",
        """\"\'\s\r\f\n\t\b\\\"\'\s\r\f\n\t\b\"""".translateEscapes())
    assertEquals("\\\\", """\\\\""".translateEscapes())
    assertEquals("\\abcd", """\\abcd""".translateEscapes())
    assertEquals("abcd\\", """abcd\\""".translateEscapes())
    assertEquals("\\abcd\\", """\\abcd\\""".translateEscapes())
    assertEquals("\\\\\\", """\\\\\\""".translateEscapes())
  }

  @inline private def erased(array: Array[String]): Array[AnyRef] =
    array.asInstanceOf[Array[AnyRef]]
}
