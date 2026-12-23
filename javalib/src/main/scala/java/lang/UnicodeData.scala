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

import scala.annotation.switch

import java.util.ScalaOps._
import java.util.ArrayList

/* This file contains automatically generated snippets.
 * To regenerate them, run the sbt task `javalibInternal/regenerateUnicodeData`.
 */

private[java] object UnicodeData {

  /* The critical piece of our Unicode database is the "data" of a code point.
   * The data is a clever bit field with the following shape:
   *
   *   propFlags (26) ++ alternatingTypes (1) ++ type (5)
   *
   * The beauty of this arrangement is that we can test with some bit magic and
   * a single branch whether a given data is such that
   *
   * - either its type field is among a bit set of types, or
   * - it has at least one property flag set among a bit set of properties.
   *
   * This is done in the method `dataHasAnyFlag`, which is the primitive used
   * by most of the boolean properties of code points.
   *
   * ---
   *
   * For code points smaller than `FirstRangeStart`, the above data is stored
   * as is in the array `dataDirect`, indexed by code point.
   *
   * For larger code points, it is stored in a partially overlapping shape, by
   * range of code points, in the array `dataRanges`. The shape is:
   *
   *   rarePropFlags (x) ++ firstCodePoint (21) ++ frequentPropFlags (5 - x)
   *     ++ alternatingTypes (1) ++ type (5)
   *
   * where `x` is computed by the data generator.
   *
   * 5 property flags can be stored for ranges. Some are stored above the
   * code point bits (rarePropFlags) while the others are stored below them
   * (frequentPropFlags). The rarePropFlags are the ones that are often off.
   * This strategy minimizes the average encoding length of the *diffs* between
   * consecutive elements of the array.
   *
   * The direct data do store some flags inside the bit area reserved for
   * `firstCodePoint`. These flags are direct-only, since they must implicitly
   * be off for code points in the ranges.
   *
   * ---
   *
   * The `alternatingTypes` flag allows to encode ranges of code points where
   * even code points have a type `a` (actually stored in the data) and odd
   * code points have a type `b = a ^ 3`.
   * Empirically, useful pairs of "alternating" types are
   *
   * - 1/2 for Lu/Ll
   * - 21/22 for Ps/Pe
   * - 29/30 for Pi/Pf
   *
   * which happen to satisfy the formula `b = a ^ 3` (e.g., 22 = 21 ^ 3), and
   * hence also `a = b ^ 3`.
   *
   * ---
   *
   * Two isXYZ methods, namely `isIdeographic` and `isMirrored`, only rely on a
   * boolean property, and not on the type. Since those properties are not even
   * very correlated to the ranges used for the main data, they receive their
   * independent arrays of ranges. We call them "ad hoc" properties.
   */

  private final val MaxCodePoint = 0x10ffff

  private final val TypeBits = 5 // types are in [0, 30]
  private final val TypeMask = (1 << TypeBits) - 1
  private final val AltTypesShift = TypeBits
  private final val AltTypesMask = 1 << AltTypesShift

  // BEGIN GENERATED: [constants]
  private final val CodePointShift = 7
  private final val FirstRangeStart = 161
  private final val RangeCount = 2891
  private final val ScriptCount = 164
  private final val ScriptBits = 8
  private final val ScriptCommon = 0
  private final val ScriptInherited = 40
  private final val ScriptGreek = 2
  private final val CasingCPBits = 17
  // END GENERATED: [constants]

  private final val CodePointBits = 21
  private final val CodePointMask = ((1 << CodePointBits) - 1) << CodePointShift

  private final val CodePointToAltTypesShift = CodePointShift - AltTypesShift

  private final val CasingCPMask = (1 << CasingCPBits) - 1
  private final val CasingInstructionFlag = 1 << CasingCPBits
  private final val CasingPayloadShift = 1 + CasingCPBits
  private final val CasingAlternatingDeltaSentinel = Int.MinValue >> CasingPayloadShift

  // Values mandated by constants of the same names in jl.Character.
  final val UNASSIGNED = 0
  final val UPPERCASE_LETTER = 1
  final val LOWERCASE_LETTER = 2
  final val TITLECASE_LETTER = 3
  final val MODIFIER_LETTER = 4
  final val OTHER_LETTER = 5
  final val NON_SPACING_MARK = 6
  final val ENCLOSING_MARK = 7
  final val COMBINING_SPACING_MARK = 8
  final val DECIMAL_DIGIT_NUMBER = 9
  final val LETTER_NUMBER = 10
  final val OTHER_NUMBER = 11
  final val SPACE_SEPARATOR = 12
  final val LINE_SEPARATOR = 13
  final val PARAGRAPH_SEPARATOR = 14
  final val CONTROL = 15
  final val FORMAT = 16
  final val PRIVATE_USE = 18
  final val SURROGATE = 19
  final val DASH_PUNCTUATION = 20
  final val START_PUNCTUATION = 21
  final val END_PUNCTUATION = 22
  final val CONNECTOR_PUNCTUATION = 23
  final val OTHER_PUNCTUATION = 24
  final val MATH_SYMBOL = 25
  final val CURRENCY_SYMBOL = 26
  final val MODIFIER_SYMBOL = 27
  final val OTHER_SYMBOL = 28
  final val INITIAL_QUOTE_PUNCTUATION = 29
  final val FINAL_QUOTE_PUNCTUATION = 30

  // Shifted variants that we use in the tests below
  private final val UnassignedType = 1 << UNASSIGNED
  private final val UpperCaseLetterType = 1 << UPPERCASE_LETTER
  private final val LowerCaseLetterType = 1 << LOWERCASE_LETTER
  private final val TitleCaseLetterType = 1 << TITLECASE_LETTER
  private final val ModifierLetterType = 1 << MODIFIER_LETTER
  private final val OtherLetterType = 1 << OTHER_LETTER
  private final val NonSpacingMarkType = 1 << NON_SPACING_MARK
  private final val EnclosingMarkType = 1 << ENCLOSING_MARK
  private final val CombiningSpacingMarkType = 1 << COMBINING_SPACING_MARK
  private final val DecimalDigitNumberType = 1 << DECIMAL_DIGIT_NUMBER
  private final val LetterNumberType = 1 << LETTER_NUMBER
  private final val OtherNumberType = 1 << OTHER_NUMBER
  private final val SpaceSeparatorType = 1 << SPACE_SEPARATOR
  private final val LineSeparatorType = 1 << LINE_SEPARATOR
  private final val ParagraphSeparatorType = 1 << PARAGRAPH_SEPARATOR
  private final val ControlType = 1 << CONTROL
  private final val FormatType = 1 << FORMAT
  private final val PrivateUseType = 1 << PRIVATE_USE
  private final val SurrogateType = 1 << SURROGATE
  private final val DashPunctuationType = 1 << DASH_PUNCTUATION
  private final val StartPunctuationType = 1 << START_PUNCTUATION
  private final val EndPunctuationType = 1 << END_PUNCTUATION
  private final val ConnectorPunctuationType = 1 << CONNECTOR_PUNCTUATION
  private final val OtherPunctuationType = 1 << OTHER_PUNCTUATION
  private final val MathSymbolType = 1 << MATH_SYMBOL
  private final val CurrencySymbolType = 1 << CURRENCY_SYMBOL
  private final val ModifierSymbolType = 1 << MODIFIER_SYMBOL
  private final val OtherSymbolType = 1 << OTHER_SYMBOL
  private final val InitialQuotePunctuationType = 1 << INITIAL_QUOTE_PUNCTUATION
  private final val FinalQuotePunctuationType = 1 << FINAL_QUOTE_PUNCTUATION

  private final val AllLetterTypes = {
    UpperCaseLetterType | LowerCaseLetterType | TitleCaseLetterType |
    ModifierLetterType | OtherLetterType
  }

  private final val AllSpaceTypes =
    SpaceSeparatorType | LineSeparatorType | ParagraphSeparatorType

  // BEGIN GENERATED: [prop-definitions]
  private final val OtherAlphabeticProp = 0x40
  private final val DirectWhitespaceProp = 0x80
  private final val NonWhitespaceISOControlProp = 0x100
  private final val OtherLowerCaseProp = 0x10000000
  private final val OtherUpperCaseProp = 0x20000000
  private final val OtherIDContinueProp = 0x40000000
  private final val OtherIDStartProp = 0x80000000
  // END GENERATED: [prop-definitions]

  /** Is the data of the given code point stored in the direct array? */
  @inline private def isDirect(cp: Int): scala.Boolean =
    Integer.unsigned_<(cp, FirstRangeStart)

  /** Gets the data of a code point from `dataRanges`, i.e., for a non-direct code point. */
  private def getDataRanges(cp: Int): Int = {
    if (Integer.unsigned_>(cp, MaxCodePoint)) {
      UNASSIGNED
    } else {
      val shiftedCP = cp << CodePointShift
      val dataRanges = this.dataRanges // local copy
      var low = 0
      var high = RangeCount

      while (low + 1 != high) {
        val mid = (low + high) >>> 1
        if (Integer.unsigned_<(shiftedCP, dataRanges(mid) & CodePointMask))
          high = mid
        else
          low = mid
      }

      val data = dataRanges(low)

      /* Mask out the code point from the data (not to confuse its bits with
       * direct-only property flags), and apply the alternatingTypes field.
       *
       * If `AltTypesMask & data` is on, and if the code point is odd, then
       * apply the `^ 3` correction.
       *
       * `parityBit` is 1 if we have to apply the `^ 3` correction, and 0
       * otherwise. Therefore, `parityBit ^ (parityBit << 1)` is 3 if we have
       * to apply the correction, and 0 otherwise.
       */
      val parityBit = (1 & cp) & (data >>> AltTypesShift)
      (data & ~CodePointMask) ^ parityBit ^ (parityBit << 1)
    }
  }

  /** Gets the data of an arbitrary code point. */
  @inline
  private def getData(cp: Int): Int =
    if (isDirect(cp)) dataDirect(cp)
    else getDataRanges(cp)

  /** Extracts the type field from the data. */
  @inline private def dataType(data: Int): Int =
    data & TypeMask

  /** Tests whether the given data has any flag set among a set of types and a
   *  set of properties.
   *
   *  Returns true iff the type of the data is among the bit set `types`, or
   *  if it has any property flag set among the bit set `props`.
   */
  @inline private def dataHasAnyFlag(data: Int, types: Int, props: Int): scala.Boolean =
    (((1 << dataType(data)) & types) | (data & props)) != 0

  /** Same but types and props are packed in a single Long (useful only on Wasm). */
  @inline private def dataHasAnyFlag(data: Int, typesAndProps: scala.Long): scala.Boolean =
    (((1L << (32 | dataType(data))) | Integer.toUnsignedLong(data)) & typesAndProps) != 0L

  /** Tests whether the data of the given code point has any flag set among a
   *  set of types and a set of properties.
   */
  @inline private def cpHasAnyFlag(cp: Int, types: Int, props: Int): scala.Boolean =
    dataHasAnyFlag(getData(cp), types, props)

  /** Same but types and props are packed in a single Long (useful only on Wasm). */
  @inline private def cpHasAnyFlag(cp: Int, typesAndProps: scala.Long): scala.Boolean =
    dataHasAnyFlag(getData(cp), typesAndProps)

  /** Tests whether the data of the given range-based code point has any flag
   *  set among a set of types and a set of properties.
   */
  @inline private def rangeCPHasAnyFlag(cp: Int, types: Int, props: Int): scala.Boolean =
    dataHasAnyFlag(getDataRanges(cp), types, props)

  /** Tests whether the given code point has the ad hoc property stored in the
   *  given range array.
   *
   *  `ranges` should be such that the property is true iff
   *  `ranges(x) <= cp < ranges(x + 1)` for `x` even.
   *
   *  It is understood that `ranges(-1) = -Infinity` and
   *  `ranges(ranges.length) = +Infinity`.
   */
  @noinline private def adHocProperty(cp: Int, ranges: Array[Int]): scala.Boolean = {
    // Invariant: `low < high` and `x ∈ [low, high)`.
    var low = -1
    var high = ranges.length
    while (low + 1 != high) {
      /* Since `high - low >= 2`, `-1 <= low < mid < high <= ranges.length`.
       * Therefore it is in bounds of the array.
       */
      val mid = (low + high) >>> 1
      if (Integer.unsigned_<(cp, ranges(mid)))
        high = mid
      else
        low = mid
    }
    // `x ∈ [low, low + 1)`, so `x = low`
    (low & 1) == 0 // true if `x` is even
  }

  // Some tests for direct code points that can be done without even looking into dataDirect

  @inline private def isDirectDigit(cp: Int): scala.Boolean =
    cp >= '0' && cp <= '9'

  @inline private def isDirectLowerCase(cp: Int): scala.Boolean =
    cp >= 'a' && cp <= 'z'

  @inline private def isDirectUpperCase(cp: Int): scala.Boolean =
    cp >= 'A' && cp <= 'Z'

  @inline private def isDirectLetter(cp: Int): scala.Boolean =
    isDirectLowerCase(cp | 0x20)

  /* This one is debatable, performance-wise, but it's still only two range
   * tests, which is probably faster than a bounds check + looking into the
   * array + bit-testing the fetched data.
   */
  @inline private def isDirectLetterOrDigit(cp: Int): scala.Boolean =
    isDirectLetter(cp) || isDirectDigit(cp)

  // Public methods (corresponding to methods in jl.Character)

  @noinline def isLowerCase(cp: Int): scala.Boolean =
    if (isDirect(cp)) isDirectLowerCase(cp)
    else rangeCPHasAnyFlag(cp, LowerCaseLetterType, OtherLowerCaseProp)

  @noinline def isUpperCase(cp: Int): scala.Boolean =
    if (isDirect(cp)) isDirectUpperCase(cp)
    else rangeCPHasAnyFlag(cp, UpperCaseLetterType, OtherUpperCaseProp)

  @noinline def isTitleCase(cp: Int): scala.Boolean =
    if (isDirect(cp)) false
    else dataType(getDataRanges(cp)) == TITLECASE_LETTER

  @noinline def isDigit(cp: Int): scala.Boolean =
    if (isDirect(cp)) isDirectDigit(cp)
    else dataType(getDataRanges(cp)) == DECIMAL_DIGIT_NUMBER

  @noinline def isDefined(cp: Int): scala.Boolean =
    if (isDirect(cp)) true
    else dataType(getDataRanges(cp)) != UNASSIGNED

  @noinline def isLetter(cp: Int): scala.Boolean =
    if (isDirect(cp)) isDirectLetter(cp)
    else rangeCPHasAnyFlag(cp, AllLetterTypes, 0)

  @noinline def isLetterOrDigit(cp: Int): scala.Boolean =
    if (isDirect(cp)) isDirectLetterOrDigit(cp)
    else rangeCPHasAnyFlag(cp, AllLetterTypes | DecimalDigitNumberType, 0)

  /* isAlphabetic.
   * The JavaDoc does not mention Other_Lowercase nor Other_Uppercase. See
   * https://docs.oracle.com/en/java/javase/26/docs/api/java.base/java/lang/Character.html#isAlphabetic(int)
   * However, the Unicode standard says that Alphabetic is a strict superset
   * of Lowercase and Uppercase, which do include those contributory
   * properties. See
   * https://www.unicode.org/reports/tr44/tr44-36.html#DerivedCoreProperties.txt
   */
  private final val AlphabeticTypes = AllLetterTypes | LetterNumberType
  private final val AlphabeticProps = OtherLowerCaseProp | OtherUpperCaseProp | OtherAlphabeticProp

  @noinline def isAlphabetic(cp: Int): scala.Boolean = {
    if (isDirect(cp))
      isDirectLetter(cp)
    else
      rangeCPHasAnyFlag(cp, AlphabeticTypes, AlphabeticProps)
  }

  @noinline def isIdeographic(cp: Int): scala.Boolean =
    adHocProperty(cp, ideographicRanges)

  private final val UnicodeIDStartTypes =
    AllLetterTypes | LetterNumberType

  private final val UnicodeIDStartProps = OtherIDStartProp

  private final val UnicodeIDPartTypes = {
    UnicodeIDStartTypes |
    ConnectorPunctuationType | DecimalDigitNumberType |
    CombiningSpacingMarkType | NonSpacingMarkType |
    FormatType // from isIdentifierIgnorable
  }

  private final val UnicodeIDPartProps =
    NonWhitespaceISOControlProp | OtherIDStartProp | OtherIDContinueProp

  private final val JavaIDStartTypes =
    UnicodeIDStartTypes | CurrencySymbolType | ConnectorPunctuationType

  private final val JavaIDStartProps = 0

  private final val JavaIDPartTypes = UnicodeIDPartTypes | CurrencySymbolType
  private final val JavaIDPartProps = NonWhitespaceISOControlProp

  @noinline def isJavaIdentifierStart(cp: Int): scala.Boolean =
    cpHasAnyFlag(cp, JavaIDStartTypes, JavaIDStartProps)

  @noinline def isJavaIdentifierPart(cp: Int): scala.Boolean =
    cpHasAnyFlag(cp, JavaIDPartTypes, JavaIDPartProps)

  @noinline def isUnicodeIdentifierStart(cp: Int): scala.Boolean =
    cpHasAnyFlag(cp, UnicodeIDStartTypes, UnicodeIDStartProps)

  @noinline def isUnicodeIdentifierPart(cp: Int): scala.Boolean =
    cpHasAnyFlag(cp, UnicodeIDPartTypes, UnicodeIDPartProps)

  @noinline def isIdentifierIgnorable(cp: Int): scala.Boolean =
    cpHasAnyFlag(cp, FormatType, NonWhitespaceISOControlProp)

  @noinline def isSpaceChar(cp: Int): scala.Boolean =
    if (isDirect(cp)) (cp | 0x80) == 0x00a0 // matches 0x0020 and 0x00a0
    else rangeCPHasAnyFlag(cp, AllSpaceTypes, 0)

  @noinline def isWhitespace(cp: Int): scala.Boolean =
    if (isDirect(cp)) dataHasAnyFlag(dataDirect(cp), 0, DirectWhitespaceProp)
    else rangeCPHasAnyFlag(cp, AllSpaceTypes, 0) && cp != 0x2007 && cp != 0x202f

  @noinline def getType(cp: Int): Int =
    dataType(getData(cp))

  @noinline def isMirrored(cp: Int): scala.Boolean =
    adHocProperty(cp, mirroredRanges)

  // Scripts

  /** Finds the script ID of the given *valid* code point. */
  def scriptIDOf(cp: Int): Int = {
    val scriptMask = (1 << ScriptBits) - 1
    val cpMask = ~scriptMask

    val shiftedCP = cp << ScriptBits
    val scriptData = this.scriptData // local copy
    var low = 0
    var high = scriptData.length

    while (low + 1 != high) {
      val mid = (low + high) >>> 1
      if (Integer.unsigned_<(shiftedCP, scriptData(mid) & cpMask))
        high = mid
      else
        low = mid
    }

    scriptData(low) & scriptMask
  }

  private lazy val scriptsByName: java.util.HashMap[String, Int] = {
    val result = new java.util.HashMap[String, Int]()
    val scriptNames = getScriptNames()
    val len = scriptNames.length()
    var ordinal = 0
    var start = 0
    var i = 0
    while (i != len) {
      val c = scriptNames.charAt(i)
      if (c < 'A') { // c == ',' || c == ';'
        result.put(scriptNames.substring(start, i), ordinal)
        if (c == ';')
          ordinal += 1
        start = i + 1
      }
      i += 1
    }
    result
  }

  /** Resolves a script name or script alias to its ID, or -1 if it does not exist. */
  def scriptIDForName(scriptName: String): Int =
    scriptsByName.getOrDefault(normalizeScriptName(scriptName), -1)

  /** Normalizes a script name to its (ASCII) uppercase.
   *
   *  This is the normalized version stored in `scriptsByName`.
   *
   *  The JavaDoc for `UnicodeScript.forName` specifies the en_US locale for
   *  casing rules. That is equivalent to ROOT, which is implicitly what we do
   *  here, like for all APIs that do not take an explicit `Locale`.
   *
   *  Unicode guarantees that script names only contain ASCII code points:
   *  [[https://www.unicode.org/reports/tr24/tr24-7.html#Assignment_Script_Names]].
   *  Therefore, we only need to convert code points whose uppercase is ASCII,
   *  rather than the full toUpperCase function. Other code points are left
   *  unchanged by this function.
   *
   *  According to the JavaDoc, we should use some form of case *folding* here.
   *  However, in practice, it seems the JDK only normalizes based on
   *  `toUpperCase`, so we do the same here.
   */
  private def normalizeScriptName(str: String): String = {
    /* Assumption (checked when generating the match): no supplementary code
     * point uppercases to an ASCII code point. Therefore, it is fine to do
     * this on a Char basis.
     */
    var result = ""
    val len = str.length()
    var i = 0
    while (i != len) {
      val c = str.charAt(i)
      val normalized: Char = if (c < 0x100) {
        if (c >= 'a' && c <= 'z') (c - ('a' - 'A')).toChar
        else c
      } else {
        (c: @switch) match {
          // BEGIN GENERATED: [non-latin1-uppercases-to-ascii]
          case 0x0131 => 0x0049
          case 0x017f => 0x0053

          // END GENERATED: [non-latin1-uppercases-to-ascii]
          case _ => c
        }
      }
      result += normalized
      i += 1
    }
    result
  }

  // Casing algorithms -- only used on Wasm-without-JS

  /* We use separate tables for uppercasing and lowercasing. For each, we have
   * 2 tables: `entries` and `instructions`. Entries in the entry table are bit
   * fields with the following format:
   *
   *   payload (31 - x) ++ instructionFlag (1) ++ firstCodePoint (x)
   *
   * `x` is computed during data generation as the bit width of the largest
   * code point with casing operations. See the constant `CasingCPBits`.
   *
   * The meaning of the payload depends on the `instructionFlag`:
   *
   * - If false (0), the payload is a signed delta; code points in the range
   *   have the same simple and full case mapping, computed as `cp + delta`.
   * - If true (1), the payload is an (unsigned) index into the `instructions`
   *   table.
   *
   * For the inline delta case, the value 0x800..0 is a sentinel meaning
   * "alternating deltas". Code points with the same parity as the first code
   * point in the range apply a delta; the others are unchanged. The delta is
   * implicitly +1 for lowercasing and -1 for uppercasing. Experimentally these
   * are the useful values.
   *
   * The `instructions` table is a continuous array with some sort of "bytecode"
   * for instructions to apply. The "opcode" is located in the 3 lsb of the
   * entry pointed to by the payload above. A full instruction may be 1 or 2
   * ints in the `instructions` table.
   *
   * The available opcodes are tailored to encode the patterns found in
   * https://www.unicode.org/Public/UNIDATA/SpecialCasing.txt
   *
   * ---
   *
   * For "direct" code points (smaller than `FirstRangeStart`), we use a
   * single range test. In the direct range, only the ASCII letters have a
   * case mapping.
   *
   * ---
   *
   * The opcodes of the `instructions` table are specified below:
   */

  private final val CasingOpMask = 0x07

  /** Apply a simple signed delta.
   *  Format: `[delta(29) opcode(3)]`.
   *  This behaves like the non-instruction entries, but is used for deltas
   *  that do not fit in `31 - x` bits.
   */
  private final val CasingOpDelta = 0x00

  /** Simple mapping with 1 `char` and full mapping with 2 `char`s.
   *  Format: `[simple(16) unused(13) opcode(3) ; c2(16) c1(16)]`.
   *  For the simple case mapping, replace by `simple`.
   *  For the full mapping, replace by a string of 2 characters `c1 + c2`.
   */
  private final val CasingOpTwoCharsWithSimple = 0x01

  /** Full mapping only with 3 `char`s.
   *  Format: `[c1(16) unused(13) opcode(3) ; c3(16) c2(16)]`.
   *  For the simple case mapping, return the original code point.
   *  For the full mapping, replace by a string of 3 characters `c1 + c2 + c3`.
   */
  private final val CasingOpThreeCharsNoSimple = 0x02

  /** Special operation for lowercasing an uppercase sigma.
   *  Format: `[unused(29) opcode(3)]` (no argument).
   *
   *  This operation applies exclusively to 0x03a3 Σ.
   *
   *  For the simple case mapping, always replace by 0x03c3 σ.
   *
   *  For the full case mapping, replace by 0x03c2 ς if we are in a
   *  `Final_Sigma` context, and 0x03c3 σ otherwise. `Final_Sigma` is specified at
   *  [[https://www.unicode.org/versions/Unicode17.0.0/core-spec/chapter-3/#G34000]]
   */
  private final val CasingOpUpperSigmaLowerCasing = 0x03

  /** Special operation for uppercasing code points in the range U+1F80 to U+1FAF.
   *  Format: `[unused(29) opcode(3)]` (no argument).
   *
   *  Look at that range in the authoritative document
   *  [[https://www.unicode.org/Public/UNIDATA/SpecialCasing.txt]]
   *  together with the description here.
   *
   *  For the simple case mapping, we uppercase with `cp | 0x0008`.
   *
   *  For the full case mapping, we first uppercase as above to get `cpU`. We
   *  must then form a string of 2 chars `full1 + full2`. `full2` is always `\u0399`.
   *  `full1` is `cpU + delta` where `delta` is computed as follows:
   *
   *  - `-128` for the range 1f80-1f8f
   *  - `-112` for the range 1f90-1f9f
   *  - `-64` for the range 1fa0-1faf
   *
   *  It turns out that delta can be computed in a branchless way as
   *  {{{
   *  -128 + (cp & 0x0010) + ((cp & 0x0020) << 1)
   *  }}}
   *  where 0x0010 is `16 = -112 - -128` and `0x0020 << 1` is `64 = -64 - -128`.
   */
  private final val CasingOpGreekYpogegrammeniProsgegrammeniRangeUpperCasing = 0x04

  @noinline def simpleToUpperCase(cp: Int): Int = {
    if (isDirect(cp)) {
      // Fast path for direct code points
      if (cp >= 'a' && cp <= 'z') cp + ('A' - 'a')
      else cp
    } else {
      val entry = findCasingEntry(cp, upperCasingEntries)
      applySimpleCasingInstr(cp, entry, alternatingDelta = -1, upperCasingInstructions)
    }
  }

  @noinline def simpleToLowerCase(cp: Int): Int = {
    if (isDirect(cp)) {
      // Fast path for direct code points
      if (cp >= 'A' && cp <= 'Z') cp + ('a' - 'A')
      else cp
    } else {
      val entry = findCasingEntry(cp, lowerCasingEntries)
      applySimpleCasingInstr(cp, entry, alternatingDelta = +1, lowerCasingInstructions)
    }
  }

  @noinline def simpleCaseFold(cp: Int): Int = {
    if (isDirect(cp)) {
      // Fast path for direct code points
      if (cp >= 'A' && cp <= 'Z') cp + ('a' - 'A')
      else cp
    } else {
      val entry = findCasingEntry(cp, caseFoldingEntries)
      applySimpleCasingInstr(cp, entry, alternatingDelta = +1, caseFoldingInstructions)
    }
  }

  /** Returns the next code point after `cp` in the case folding loop of `cp`.
   *
   *  Each code point belongs to a case folding loop, which cycles through all
   *  the code points that fold to the same one. By cycling through a full loop,
   *  we can test all the code points that would be equal modulo case folding.
   *
   *  This is particularly useful in combination with a `CodePointSet`. If we
   *  have a set `S` and a code point `x`, and we have to test whether `x`
   *  belongs to `S` "module case folding", we have to test whether there
   *  exists `y ∈ S` such that `simpleCaseFold(y) = simpleCaseFold(x)`.
   *  Stated like that, it is very expensive. However, it is equivalent to
   *  testing whether there exists `y ∈ caseFoldLoop(cp)` such that `y ∈ S`.
   *  Since case folding loops are short, that is efficient.
   *
   *  See [[https://swtch.com/~rsc/regexp/regexp3.html#i18n]].
   */
  @noinline def simpleCaseFoldLoop(cp: Int): Int = {
    val entry = findCasingEntry(cp, caseFoldingLoopEntries)

    /* Although the tables for simpleCaseFoldLoop are created very similarly
     * to the other casing operations, the meaning of the
     * AlternatingDeltaSentinel is quite different.
     * Therefore, we have a special version of processing the entry here.
     */
    if ((entry & CasingInstructionFlag) == 0) {
      // Inline delta
      val delta = entry >> CasingPayloadShift // signed shift on purpose
      if (delta != CasingAlternatingDeltaSentinel) {
        cp + delta
      } else {
        /* If `cp` and `entry` have the same parity, +1, otherwise -1.
         * If they have the same parity, then
         *   -((cp ^ entry) & 1) | 1 === -(0) | 1 === +1
         * Otherwise,
         *   -((cp ^ entry) & 1) | 1 === -(1) | 1 === -1
         */
        cp + (-((cp ^ entry) & 1) | 1)
      }
    } else {
      // Instruction in the instructions array; it must be a delta
      val index = entry >>> CasingPayloadShift
      val instr = caseFoldingLoopInstructions(index)
      cp + (instr >> 3) // signed shift on purpose
    }
  }

  @noinline def fullToUpperCase(str: String): String = {
    fullCaseMapping(str, 'a', 'A' - 'a', alternatingDelta = -1,
        upperCasingEntries, upperCasingInstructions)
  }

  @noinline def fullToLowerCase(str: String): String = {
    fullCaseMapping(str, 'A', 'a' - 'A', alternatingDelta = +1,
        lowerCasingEntries, lowerCasingInstructions)
  }

  @inline
  private def findCasingEntry(cp: Int, entries: Array[Int]): Int =
    entries(findCasingEntryIndex(cp, entries))

  private def findCasingEntryIndex(cp: Int, entries: Array[Int]): Int = {
    var low = 0
    var high = entries.length

    while (low + 1 != high) {
      val mid = (low + high) >>> 1
      if (Integer.unsigned_<(cp, entries(mid) & CasingCPMask))
        high = mid
      else
        low = mid
    }

    low
  }

  private def applySimpleCasingInstr(cp: Int, entry: Int, alternatingDelta: Int,
      instructions: Array[Int]): Int = {

    if ((entry & CasingInstructionFlag) == 0) {
      // Inline delta
      simpleInlineDeltaMapping(cp, entry, alternatingDelta)
    } else {
      // Instruction in the instructions array
      val index = entry >>> CasingPayloadShift
      val instr = instructions(index)
      ((instr & CasingOpMask): @switch) match {
        case CasingOpDelta =>
          cp + (instr >> 3) // signed shift on purpose
        case CasingOpTwoCharsWithSimple =>
          instr >>> 16 // `simple` field of the instruction
        case CasingOpThreeCharsNoSimple =>
          cp
        case CasingOpUpperSigmaLowerCasing =>
          0x03c3 // σ Greek small letter sigma (non-final)
        case CasingOpGreekYpogegrammeniProsgegrammeniRangeUpperCasing =>
          cp | 0x0008
      }
    }
  }

  private def fullCaseMapping(
      str: String,
      firstASCIILetterToChange: Int,
      asciiLetterDelta: Int,
      alternatingDelta: Int,
      entries: Array[Int],
      instructions: Array[Int]
  ): String = {
    var result = ""
    val len = str.length()
    var i = 0

    while (i != len) {
      val char = str.charAt(i)
      val cp = char.toInt // almost all code points of interest are in the BMP
      if (isDirect(cp)) {
        // Fast path for direct code points
        if (Integer.unsigned_<(cp - firstASCIILetterToChange, 26))
          result += (cp + asciiLetterDelta).toChar
        else
          result += char
        i += 1
      } else if (!Character.isHighSurrogate(char)) {
        // Non-direct BMP code point, which can have extra instructions
        val entry = findCasingEntry(cp, entries)

        if ((entry & CasingInstructionFlag) == 0) {
          // Inline delta
          result += simpleInlineDeltaMapping(cp, entry, alternatingDelta).toChar
        } else {
          // Instruction in the instructions array
          val index = entry >>> CasingPayloadShift
          val instr = instructions(index)
          ((instr & CasingOpMask): @switch) match {
            case CasingOpDelta =>
              val delta = instr >> 3 // signed shift on purpose
              result += (cp + delta).toChar
            case CasingOpTwoCharsWithSimple =>
              // Read the two chars in the next instruction
              val c1c2 = instructions(index + 1)
              result = result + c1c2.toChar + (c1c2 >>> 16).toChar
            case CasingOpThreeCharsNoSimple =>
              // c1 is in the first instruction, c2 and c3 in the second one
              val c2c3 = instructions(index + 1)
              result = result + (instr >>> 16).toChar + c2c3.toChar + (c2c3 >>> 16).toChar
            case CasingOpUpperSigmaLowerCasing =>
              if (isFinalSigma(str, i))
                result += '\u03c2' // ς Greek small letter final sigma
              else
                result += '\u03c3' // σ Greek small letter sigma
            case CasingOpGreekYpogegrammeniProsgegrammeniRangeUpperCasing =>
              // Perform the magical incantation in the description
              val c1 = (cp | 0x0008) - 128 + (cp & 0x0010) + ((cp & 0x0020) << 1)
              result = result + c1.toChar + '\u0399'
          }
        }

        i += 1
      } else {
        // Maybe a supplementary code point, which can only have a simple, small delta
        val actualCP = str.codePointAt(i)
        val entry = findCasingEntry(actualCP, entries)
        // Assert (checked when building the database): entry is a simple, non-alternating small delta
        val mappedCP = actualCP + (entry >> CasingPayloadShift)
        result += Character.toString(mappedCP)
        i += Character.charCount(actualCP)
      }
    }

    result
  }

  /** Computes the mapping of a code point for a simple, inline delta entry. */
  @inline
  private def simpleInlineDeltaMapping(cp: Int, entry: Int, alternatingDelta: Int): Int = {
    val delta = entry >> CasingPayloadShift // signed shift on purpose
    if (delta != CasingAlternatingDeltaSentinel) {
      cp + delta
    } else {
      /* If `cp` and `entry` have the same parity, apply `alternatingDelta`, otherwise 0.
       * If they have the same parity, then
       *   (-1 + ((cp ^ entry) & 1) === (-1 + 0) === -1 === 11...11b
       * Otherwise,
       *   (-1 + ((cp ^ entry) & 1) === (-1 + 1) ===  0 === 00...00b
       */
      cp + (alternatingDelta & (-1 + ((cp ^ entry) & 1)))
    }
  }

  @inline
  private def isFinalSigma(str: String, index: Int): scala.Boolean = {
    !testCaseIgnorableChainThenCasedAfter(str, index + 1) &&
    testCaseIgnorableChainThenCasedBefore(str, index)
  }

  /* From https://www.unicode.org/versions/Unicode17.0.0/core-spec/chapter-3/#G34000
   * in the paragraphs under Table 3-17:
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
   * In order to implement this detail, the test on `cpIsCaseIgnorable` comes
   * before the test on `dataIsCased` in the 2 functions below.
   */

  private def testCaseIgnorableChainThenCasedAfter(str: String, start: Int): scala.Boolean = {
    // scalastyle:off return
    val len = str.length()
    var i = start
    while (i != len) {
      val cp = str.codePointAt(i)
      val data = getData(cp)
      if (!cpIsCaseIgnorable(cp, data))
        return dataIsCased(data)
      i += Character.charCount(cp)
    }
    false
    // scalastyle:on return
  }

  private def testCaseIgnorableChainThenCasedBefore(str: String, start: Int): scala.Boolean = {
    // scalastyle:off return
    var i = start
    while (i != 0) {
      val cp = str.codePointBefore(i)
      val data = getData(cp)
      if (!cpIsCaseIgnorable(cp, data))
        return dataIsCased(data)
      i -= Character.charCount(cp)
    }
    false
    // scalastyle:on return
  }

  /** Does a code point with the given data have the `Cased` derived property?
   *
   *  See https://www.unicode.org/reports/tr44/tr44-36.html#Cased
   */
  private def dataIsCased(data: Int): scala.Boolean = {
    // Generated from: Lowercase + Uppercase + Lt
    dataHasAnyFlag(
      data,
      LowerCaseLetterType | UpperCaseLetterType | TitleCaseLetterType,
      OtherLowerCaseProp | OtherUpperCaseProp
    )
  }

  /** Does the code point `cp` with the given data have the `Case_Ignorable` derived property?
   *
   *  See https://www.unicode.org/reports/tr44/tr44-36.html#Case_Ignorable
   */
  private def cpIsCaseIgnorable(cp: Int, data: Int): scala.Boolean = {
    /* Generated from: Mn + Me + Cf + Lm + Sk +
     * Word_Break=MidLetter + Word_Break=MidNumLet + Word_Break=Single_Quote
     *
     * The code points with the given Word_Break are explicitly listed in the
     * array `caseIgnorableExtra`. As an optimization, since we have the data
     * anyway, we check that the general category is among Po Pi Pf.
     */
    val CaseIgnorableTypes =
      NonSpacingMarkType | EnclosingMarkType | FormatType | ModifierLetterType | ModifierSymbolType
    val CaseIgnorableExtraTypes =
      OtherPunctuationType | InitialQuotePunctuationType | FinalQuotePunctuationType

    dataHasAnyFlag(data, CaseIgnorableTypes, 0) || {
      dataHasAnyFlag(data, CaseIgnorableExtraTypes, 0) && caseIgnorableExtraContains(cp)
    }
  }

  @inline // single call site
  private def caseIgnorableExtraContains(cp: Int): scala.Boolean = {
    // scalastyle:off return
    val extras = caseIgnorableExtra // local copy
    val len = extras.length
    var i = 0
    while (i != len) {
      if (extras(i) == cp)
        return true
      i += 1
    }
    false
    // scalastyle:on return
  }

  // --- Support for the regex engine on WasmModule ---

  /* The logic here really belongs to ju.regex.*. But they want to access flags
   * and algorithms for UnicodeData. Rather than making all the internals of
   * UnicodeData visible to private[java], we implement some of the logic in
   * UnicodeData and only expose that outside.
   */

  private[java] sealed abstract class CodePointSet {
    import CodePointSet._

    def contains(cp: Int): scala.Boolean

    def union(that: CodePointSet): CodePointSet = that match {
      case that: Union => that.union(this)
      case _           => this.toUnion.union(that)
    }

    def unionInclusiveRange(start: Int, end: Int): CodePointSet =
      union(inclusiveRange(start, end))

    def unionOneCodePoint(cp: Int): CodePointSet =
      union(single(cp))

    def complement(): CodePointSet =
      new Complement(this)

    def toUnion: Union

    def toExplicit: Explicit

    /** Maps every element of this set through the simple case folding function.
     *
     *  The resulting set may still contain elements of this set before folding.
     *  Formally, the guarantee is the following. Let `S` be this set, and let
     *  `F` be `{ simpleCaseFolding(x) | x ∈ S }`. Then this methods returns a
     *  set `R` such that `F ⊆ R ⊆ (F ∪ S)`.
     *
     *  This loose guarantee is enough for the purpose of testing inclusion
     *  modulo case folding, since the additional elements will not be tested.
     *  It is sometimes easier to construct the larger set. For example, the
     *  case-folded set of `\p{L}` can be `\p{L}` itself; it does not have to
     *  excluded individual code points that fold to something else in `\p{L}`.
     */
    def mapBySimpleCaseFolding(): CodePointSet = {
      // Hopefully we never get here in practice, because this is horrible.
      toExplicit.mapBySimpleCaseFolding()
    }
  }

  private[java] object CodePointSet {
    @inline private def from(n: Int): scala.Long = -1L << n
    @inline private def to(n: Int): scala.Long = -1L >>> (63 - n)
    @inline private def fromTo(s: Int, e: Int): scala.Long = from(s) & to(e)

    val emptyExplicit: Explicit = new Explicit(0L, 0L, null)

    def single(cp: Int): CodePointSet = {
      if (Integer.unsigned_<(cp, 0x80)) {
        if ((cp & 0x40) == 0)
          new Explicit(1L << cp, 0L, null)
        else
          new Explicit(0L, 1L << cp, null)
      } else {
        new Explicit(0L, 0L, Array(cp, cp + 1))
      }
    }

    /** Creates an explicit inclusive range of code points [start, end].
     *
     *  In regular expressions, this typically comes from character classes of
     *  the form `[x-y]`.
     *
     *  Requires `start <= end`.
     */
    def inclusiveRange(start: Int, end: Int): Explicit = {
      var asciiLo = 0L
      var asciiHi = 0L
      var nonASCIIRanges: Array[Int] = null

      if (end < 0x80) {
        // Create a bit set

        if (end < 0x40) {
          asciiLo = fromTo(start, end)
        } else if (start >= 0x40) {
          asciiHi = fromTo(start, end)
        } else {
          asciiLo = from(start)
          asciiHi = to(end)
        }
      } else {
        if (start >= 0x80) {
          nonASCIIRanges = Array(start, end + 1)
        } else {
          nonASCIIRanges = Array(0x80, end + 1)
          if (start >= 0x40) {
            asciiHi = from(start)
          } else {
            asciiHi = -1
            asciiLo = from(start)
          }
        }
      }

      new Explicit(asciiLo, asciiHi, nonASCIIRanges)
    }

    def fromRanges(ranges: Array[Int]): Explicit = {
      val len = ranges.length
      var i = 0

      var asciiLo = 0L
      var asciiHi = 0L

      while (i != len && ranges(i) < 0x80) {
        val cp = ranges(i)
        if (cp < 0x40) {
          asciiLo ^= from(cp)
          asciiHi = ~asciiHi
        } else {
          asciiHi ^= from(cp)
        }
        i += 1
      }

      val nonASCIIRanges = if (i == 0) {
        ranges
      } else if ((i & 1) == 0) {
        java.util.Arrays.copyOfRange(ranges, i, len)
      } else {
        val r = new Array[Int](len - (i - 1))
        r(0) = 0x80
        System.arraycopy(ranges, i, r, 1, len - i)
        r
      }

      new Explicit(asciiLo, asciiHi, nonASCIIRanges)
    }

    /** Empty set of code points. */
    object Empty extends CodePointSet {
      def contains(cp: Int): scala.Boolean = false

      override def union(that: CodePointSet): CodePointSet = that

      def toUnion: Union = new Union(null, null, null, null)

      def toExplicit: Explicit = emptyExplicit

      override def mapBySimpleCaseFolding(): CodePointSet = this
    }

    /** Explicit set of code points.
     *
     *  Uses a bit set for ASCII code points, and ranges for other code points.
     */
    final class Explicit(
        // bit set for ASCII code points (128 bits)
        private val asciiLo: scala.Long,
        private val asciiHi: scala.Long,
        // ranges in the style of adHocProperty, nullable
        private val nonASCIIRanges: Array[Int]
    ) extends CodePointSet {
      def contains(cp: Int): scala.Boolean = {
        if (Integer.unsigned_<(cp, 0x80)) {
          val bitSet = if ((cp & 0x40) == 0) asciiLo else asciiHi
          (bitSet & (1L << cp)) != 0L
        } else {
          nonASCIIRanges != null && adHocProperty(cp, nonASCIIRanges)
        }
      }

      def union(that: Explicit): Explicit = {
        val asciiLo = this.asciiLo | that.asciiLo
        val asciiHi = this.asciiHi | that.asciiHi

        val nonASCIIRanges = {
          if (this.nonASCIIRanges == null) that.nonASCIIRanges
          else if (that.nonASCIIRanges == null) this.nonASCIIRanges
          else mergeRanges(this.nonASCIIRanges, that.nonASCIIRanges)
        }

        new Explicit(asciiLo, asciiHi, nonASCIIRanges)
      }

      private def mergeRanges(xs: Array[Int], ys: Array[Int]): Array[Int] = {
        // This is similar in spirit to the merge step of a merge sort

        val xsLen = xs.length
        val ysLen = ys.length
        val out = new Array[Int](xsLen + ysLen)

        var xsIndex = 0
        var ysIndex = 0
        var outIndex = 0

        /* By construction, at all times we are in a "true zone" of ws iff
         * (wsIndex & 1) != 0, for ws in xs, ys or out.
         *
         * Loop invariant: we are in a true zone of out iff we are in a
         * true zone of xs or of ys (non-exclusive). In formula, iff
         * ((xsIndex | ysIndex) & 1) == (outIndex & 1).
         */

        while (xsIndex != xsLen && ysIndex != ysLen) {
          val x = xs(xsIndex)
          val y = ys(ysIndex)

          val cp = if (x <= y) {
            xsIndex += 1
            if (x == y)
              ysIndex += 1
            x
          } else {
            ysIndex += 1
            y
          }

          // If the invariant is broken, store `cp` and advance outIndex to recover the invariant
          if (((xsIndex | ysIndex) & 1) != (outIndex & 1)) {
            out(outIndex) = cp
            outIndex += 1
          }
        }

        /* If the finished side ended in a true zone, we will stay forever in a true zone.
         * Otherwise, we will follow the other side until the end.
         */
        if (xsIndex == xsLen) {
          if ((xsIndex & 1) == 0) {
            // Follow ys until the end
            val ysRemaining = ysLen - ysIndex
            System.arraycopy(ys, ysIndex, out, outIndex, ysRemaining)
            outIndex += ysRemaining
          }
        } else {
          if ((ysIndex & 1) == 0) {
            // Follow xs until the end
            val xsRemaining = xsLen - xsIndex
            System.arraycopy(xs, xsIndex, out, outIndex, xsRemaining)
            outIndex += xsRemaining
          }
        }

        // Truncate the result
        java.util.Arrays.copyOf(out, outIndex)
      }

      override def union(that: CodePointSet): CodePointSet = {
        that match {
          case that: Explicit =>
            union(that)
          case _ =>
            super.union(that)
        }
      }

      override def complement(): Explicit = {
        val nonASCIIRanges = this.nonASCIIRanges // local copy

        val nonASCIIRangesComplement = if (nonASCIIRanges == null) {
          // false everywhere -> true everywhere
          Array(0x80)
        } else if (nonASCIIRanges(0) != 0x80) {
          // it was false from 0x80 onwards; add a leading 0x80 to make it true until the next item
          val res = new Array[Int](nonASCIIRanges.length + 1)
          res(0) = 0x80
          System.arraycopy(nonASCIIRanges, 0, res, 1, nonASCIIRanges.length)
          res
        } else {
          // it was true from 0x80 onwards; remove it so it's false until the next item
          if (nonASCIIRanges.length == 1)
            null
          else
            java.util.Arrays.copyOfRange(nonASCIIRanges, 1, nonASCIIRanges.length)
        }

        new Explicit(~asciiLo, ~asciiHi, nonASCIIRangesComplement)
      }

      def toUnion: Union =
        new Union(this, null, null, null)

      def toExplicit: Explicit = this

      override def mapBySimpleCaseFolding(): CodePointSet = {
        // scalastyle:off return

        val foldedASCII = new Explicit(
          this.asciiLo,
          this.asciiHi | ((this.asciiHi & fromTo('A', 'Z')) << ('a' - 'A')),
          null
        )

        val nonASCIIRanges = this.nonASCIIRanges // local copy
        if (nonASCIIRanges == null)
          return foldedASCII

        // scalastyle:on return

        val entries = UnicodeData.caseFoldingEntries
        val altDelta = +1 // like toLowerCase
        val instructions = UnicodeData.caseFoldingInstructions

        def startCPOfEntry(entryIndex: Int): Int =
          entries(entryIndex) & CasingCPMask

        def endCPInclusiveOfEntry(entryIndex: Int): Int =
          if (entryIndex == entries.length - 1) MaxCodePoint
          else startCPOfEntry(entryIndex + 1) - 1

        val foldedRanges = new java.util.ArrayList[Explicit]()

        def processOneInclusiveRange(start: Int, endInclusive: Int): Unit = {
          val startEntryIndex = findCasingEntryIndex(start, entries)
          val endEntryIndex = findCasingEntryIndex(endInclusive, entries)

          def makeAndAddCanonRange(start: Int, endInclusive: Int, commonEntryIndex: Int): Unit = {
            val commonEntry = entries(commonEntryIndex)
            val targetStart = applySimpleCasingInstr(start, commonEntry, altDelta, instructions)
            val targetEnd = applySimpleCasingInstr(endInclusive, commonEntry, altDelta, instructions)
            foldedRanges.add(inclusiveRange(targetStart, targetEnd))
          }

          if (startEntryIndex == endEntryIndex) {
            makeAndAddCanonRange(start, endInclusive, startEntryIndex)
          } else {
            // From `start` until the end of its range
            makeAndAddCanonRange(
                start, endCPInclusiveOfEntry(startEntryIndex), startEntryIndex)

            // Entire ranges between `start` and `end`
            for (entryIndex <- (startEntryIndex + 1) until endEntryIndex) {
              makeAndAddCanonRange(startCPOfEntry(entryIndex),
                  endCPInclusiveOfEntry(entryIndex), entryIndex)
            }

            // From the start of the range of `end` until `end`
            makeAndAddCanonRange(
                startCPOfEntry(endEntryIndex), endInclusive, endEntryIndex)
          }
        }

        val rangesLen = nonASCIIRanges.length
        val rangesLenEven = rangesLen & ~1
        var i = 0
        while (i != rangesLenEven) {
          processOneInclusiveRange(nonASCIIRanges(i), nonASCIIRanges(i + 1) - 1)
          i += 2
        }
        if (rangesLen != rangesLenEven)
          processOneInclusiveRange(nonASCIIRanges(rangesLenEven), MaxCodePoint)

        // Now we've got all our folded ranges. Merge them.
        // TODO? Should we do this along a binary tree to get Θ(n log n) behavior?
        var result = foldedASCII
        foldedRanges.forEach(r => result = result.union(r))
        result
      }
    }

    /** A set of code points based on data (types and props). */
    final class Data(
        private val types: Int,
        private val props: Int
    ) extends CodePointSet {
      def contains(cp: Int): scala.Boolean =
        cpHasAnyFlag(cp, types, props)

      override def union(that: CodePointSet): CodePointSet = {
        that match {
          case that: Data => this.union(that)
          case _          => super.union(that)
        }
      }

      def union(that: Data): Data =
        new Data(this.types | that.types, this.props | that.props)

      override def complement(): CodePointSet = {
        if (props == 0) {
          // Only types -> complement the type set
          new Data(~types, 0)
        } else {
          super.complement()
        }
      }

      def toUnion: Union =
        new Union(null, this, null, null)

      def toExplicit: Explicit = {
        // local copies
        val types = this.types
        val props = this.props
        val dataDirect = UnicodeData.dataDirect
        val dataRanges = UnicodeData.dataRanges

        val ranges = new Array[Int](FirstRangeStart + RangeCount) // worst case
        var rangesSize = 0

        for (cp <- 0 until FirstRangeStart) {
          val containsThisCP = dataHasAnyFlag(dataDirect(cp), types, props)
          val containsLastCP = (rangesSize & 1) != 0
          if (containsThisCP != containsLastCP) {
            ranges(rangesSize) = cp
            rangesSize += 1
          }
        }

        for (i <- 0 until RangeCount) {
          // FIXME This does not handle ranges with alternating types!
          val entry = dataRanges(i)
          val containsThisRange = dataHasAnyFlag(entry & ~CodePointMask, types, props)
          val containsLastRange = (rangesSize & 1) != 0
          if (containsThisRange != containsLastRange) {
            ranges(rangesSize) = (entry & CodePointMask) >>> CodePointShift
            rangesSize += 1
          }
        }

        fromRanges(java.util.Arrays.copyOf(ranges, rangesSize))
      }

      override def mapBySimpleCaseFolding(): CodePointSet = {
        if ((props & (OtherUpperCaseProp | OtherLowerCaseProp)) == OtherUpperCaseProp) {
          /* Matches UpperCase but not LowerCase; will need the full expansion.
           * Hopefully nobody requests such a thing in a case-insensitive context!
           */
          super.mapBySimpleCaseFolding()
        } else {
          /* Categories containing code points that fold to a code point in a different category.
           * All of the relevant code points fold to a code point in the category Ll.
           */
          val ProblematicTypes = UpperCaseLetterType | TitleCaseLetterType | NonSpacingMarkType
          val myProblematicTypes = types & ProblematicTypes

          if (myProblematicTypes == 0 || (types & LowerCaseLetterType) != 0) {
            // All folded code points already belong to this set
            this
          } else if (myProblematicTypes == NonSpacingMarkType) {
            // Special case; we only have to add one code point to the set
            this.union(new Explicit(0L, 0L, Array(0x03b9, 0x03b9 + 1)))
          } else {
            /* Matches Lu and/or Lt but not Ll; will need the full expansion.
             * Again, hopefully nobody does this.
             */
            super.mapBySimpleCaseFolding()
          }
        }
      }
    }

    /** A set of scripts, using a bit set of script IDs. */
    final class Scripts(
        private val bits0: scala.Long,
        private val bits1: scala.Long,
        private val bits2: scala.Long
    ) extends CodePointSet {
      def contains(cp: Int): scala.Boolean =
        containsScript(scriptIDOf(cp))

      @inline
      private def containsScript(script: Int): scala.Boolean = {
        val bitSet = {
          if (script < 64) bits0
          else if (script < 128) bits1
          else bits2
        }
        (bitSet & (1L << script)) != 0L
      }

      override def union(that: CodePointSet): CodePointSet = {
        that match {
          case that: Scripts => this.union(that)
          case _             => super.union(that)
        }
      }

      def union(that: Scripts): Scripts =
        new Scripts(this.bits0 | that.bits0, this.bits1 | that.bits1, this.bits2 | that.bits2)

      override def complement(): CodePointSet = {
        // Code points are partitioned into scripts, so take the complement of the script set
        new Scripts(
          ~bits0,
          ~bits1,
          ((1 << ScriptCount) - 1) ^ bits2
        )
      }

      def toUnion: Union =
        new Union(null, null, this, null)

      def toExplicit: Explicit = {
        val scriptData = UnicodeData.scriptData // local copy
        val len = scriptData.length

        val scriptMask = (1 << ScriptBits) - 1

        val ranges = new Array[Int](len) // worst case
        var rangesSize = 0

        var i = 0
        while (i != len) {
          val entry = scriptData(i)
          val containsThisRange = containsScript(entry & scriptMask)
          val containsLastRange = (rangesSize & 1) != 0
          if (containsThisRange != containsLastRange) {
            ranges(rangesSize) = (entry >>> ScriptBits)
            rangesSize += 1
          }
          i += 1
        }

        fromRanges(java.util.Arrays.copyOf(ranges, rangesSize))
      }

      override def mapBySimpleCaseFolding(): CodePointSet = {
        var result: CodePointSet = this

        // Special-cases: two code points that fold to another script (they both fold to Greek)
        if (!containsScript(ScriptGreek)) {
          // ASCII µ -> Greek small letter μ
          if (containsScript(ScriptCommon))
            result = result.union(CodePointSet.single(0x03bc))

          // Combining Greek Ypogegrammeni -> Greek small letter ι
          if (containsScript(ScriptInherited))
            result = result.union(CodePointSet.single(0x03b9))
        }

        result
      }
    }

    /** The complement of another set. */
    final class Complement(complemented: CodePointSet) extends CodePointSet {
      def contains(cp: Int): scala.Boolean = !complemented.contains(cp)

      override def complement(): CodePointSet = complemented

      def toUnion: Union =
        new Union(null, null, null, Array(this))

      def toExplicit: Explicit =
        complemented.toExplicit.complement()
    }

    /** An explicit union of other sets. */
    final class Union(
        private val explicit: Explicit, // nullable
        private val data: Data, // nullable
        private val scripts: Scripts, // nullable
        private val complements: Array[Complement] // nullable
    ) extends CodePointSet {
      def contains(cp: Int): scala.Boolean = {
        // scalastyle:off return
        if (explicit != null && explicit.contains(cp))
          return true

        if (data != null && data.contains(cp))
          return true

        if (scripts != null && scripts.contains(cp))
          return true

        if (complements != null) {
          val len = complements.length
          var i = 0
          while (i != len) {
            if (complements(i).contains(cp))
              return true
            i += 1
          }
        }

        false
        // scalastyle:on return
      }

      override def union(that: CodePointSet): Union = {
        that match {
          case that: Explicit   => union(that)
          case that: Data       => union(that)
          case that: Scripts    => union(that)
          case that: Complement => union(that)
          case that: Union      => union(that)
          case Empty            => this
        }
      }

      def union(that: Explicit): Union = {
        val mergedExplicit =
          if (this.explicit == null) that
          else this.explicit.union(that)
        new Union(mergedExplicit, data, scripts, complements)
      }

      def union(that: Data): Union = {
        val mergedData =
          if (this.data == null) that
          else this.data.union(that)
        new Union(explicit, mergedData, scripts, complements)
      }

      def union(that: Scripts): Union = {
        val mergedScripts =
          if (this.scripts == null) that
          else this.scripts.union(that)
        new Union(explicit, data, mergedScripts, complements)
      }

      def union(that: Complement): Union =
        unionComplements(Array(that))

      def union(that: Union): Union = {
        var result: Union = this
        if (that.explicit != null)
          result = result.union(that.explicit)
        if (that.data != null)
          result = result.union(that.data)
        if (that.scripts != null)
          result = result.union(that.scripts)
        if (that.complements != null)
          result = result.unionComplements(that.complements)
        result
      }

      private def unionComplements(that: Array[Complement]): Union = {
        val complements = this.complements // local copy

        val mergedComplements = if (complements == null) {
          that
        } else {
          val res = new Array[Complement](complements.length + that.length)
          System.arraycopy(complements, 0, res, 0, complements.length)
          System.arraycopy(that, 0, res, complements.length, that.length)
          res
        }

        new Union(explicit, data, scripts, mergedComplements)
      }

      def toUnion: Union = this

      def toExplicit: Explicit = {
        var result: Explicit =
          if (explicit != null) explicit
          else emptyExplicit

        if (data != null)
          result = result.union(data.toExplicit)
        if (scripts != null)
          result = result.union(scripts.toExplicit)

        if (complements != null) {
          val len = complements.length
          var i = 0
          while (i != len) {
            result = result.union(complements(i).toExplicit)
            i += 1
          }
        }

        result
      }
    }

    private val AllProps: java.util.HashMap[String, CodePointSet] = {
      val ps = new java.util.HashMap[String, CodePointSet]

      def addTypes(name: String, types: Int): Unit =
        ps.put(name, new Data(types, 0))

      def addData(name: String, types: Int, props: Int): Unit =
        ps.put(name, new Data(types, props))

      def addRanges(name: String, ranges: Array[Int]): Unit =
        ps.put(name, fromRanges(ranges))

      // General categories

      addTypes("Lu", LowerCaseLetterType)
      addTypes("Ll", UpperCaseLetterType)
      addTypes("Lt", TitleCaseLetterType)
      addTypes("LC", LowerCaseLetterType | UpperCaseLetterType | TitleCaseLetterType)
      addTypes("Lm", ModifierLetterType)
      addTypes("Lo", OtherLetterType)
      addTypes("L", AllLetterTypes)

      addTypes("Mn", NonSpacingMarkType)
      addTypes("Mc", CombiningSpacingMarkType)
      addTypes("Me", EnclosingMarkType)
      addTypes("M", NonSpacingMarkType | CombiningSpacingMarkType | EnclosingMarkType)

      addTypes("Nd", DecimalDigitNumberType)
      addTypes("Nl", LetterNumberType)
      addTypes("No", OtherNumberType)
      addTypes("N", DecimalDigitNumberType | LetterNumberType | OtherNumberType)

      addTypes("Pc", ConnectorPunctuationType)
      addTypes("Pd", DashPunctuationType)
      addTypes("Ps", StartPunctuationType)
      addTypes("Pe", EndPunctuationType)
      addTypes("Pi", InitialQuotePunctuationType)
      addTypes("Pf", FinalQuotePunctuationType)
      addTypes("Po", OtherPunctuationType)
      addTypes("P",
          ConnectorPunctuationType | DashPunctuationType | StartPunctuationType |
          EndPunctuationType | InitialQuotePunctuationType | FinalQuotePunctuationType |
          OtherPunctuationType)

      addTypes("Sm", MathSymbolType)
      addTypes("Sc", CurrencySymbolType)
      addTypes("Sk", ModifierSymbolType)
      addTypes("So", OtherSymbolType)
      addTypes("S", MathSymbolType | CurrencySymbolType | ModifierSymbolType | OtherSymbolType)

      addTypes("Zs", SpaceSeparatorType)
      addTypes("Zl", LineSeparatorType)
      addTypes("Zp", ParagraphSeparatorType)
      addTypes("Z", AllSpaceTypes)

      addTypes("Cc", ControlType)
      addTypes("Cf", FormatType)
      addTypes("Cs", SurrogateType)
      addTypes("Co", PrivateUseType)
      addTypes("Cn", UnassignedType)
      addTypes("C", ControlType | FormatType | SurrogateType | PrivateUseType | UnassignedType)

      // Other data-based properties

      addData("Lowercase", LowerCaseLetterType, OtherLowerCaseProp)
      addData("Uppercase", UpperCaseLetterType, OtherUpperCaseProp)
      addData("Alphabetic", AlphabeticTypes, AlphabeticProps)

      addData("JavaIdentifierStart", JavaIDStartTypes, JavaIDStartProps)
      addData("JavaIdentifierPart", JavaIDPartTypes, JavaIDPartProps)
      addData("UnicodeIdentifierStart", UnicodeIDStartTypes, UnicodeIDStartProps)
      addData("UnicodeIdentifierPart", UnicodeIDPartTypes, UnicodeIDPartProps)

      // Range-based properties

      addRanges("Ideographic", ideographicRanges)
      addRanges("Bidi_Mirrored", mirroredRanges)
      addRanges("White_Space", whiteSpaceRanges)
      addRanges("Hex_Digit", hexDigitRanges)
      addRanges("Join_Control", joinControlRanges)
      addRanges("Noncharacter_Code_Point", noncharacterRanges)

      // Scripts

      for (scriptID <- 0 until 64)
        ps.put(s"sc=$scriptID", new Scripts(1L << scriptID, 0L, 0L))
      for (scriptID <- 64 until 128)
        ps.put(s"sc=$scriptID", new Scripts(0L, 1L << scriptID, 0L))
      for (scriptID <- 128 until ScriptCount)
        ps.put(s"sc=$scriptID", new Scripts(0L, 0L, 1L << scriptID))

      ps
    }

    def getProperty(name: String): CodePointSet = {
      val set = AllProps.get(name)
      if (set == null)
        throw new IllegalArgumentException(s"Unknown Unicode property '$name'")
      set
    }
  }

  // --- Data ---

  private val dataDirect: Array[Int] = Array(
      // BEGIN GENERATED: [unicode-data-direct]
      0x10f, 0x10f, 0x10f, 0x10f, 0x10f, 0x10f, 0x10f, 0x10f, 0x10f, 0x8f,
      0x8f, 0x8f, 0x8f, 0x8f, 0x10f, 0x10f, 0x10f, 0x10f, 0x10f, 0x10f, 0x10f,
      0x10f, 0x10f, 0x10f, 0x10f, 0x10f, 0x10f, 0x10f, 0x8f, 0x8f, 0x8f, 0x8f,
      0x8c, 0x18, 0x18, 0x18, 0x1a, 0x18, 0x18, 0x18, 0x15, 0x16, 0x18, 0x19,
      0x18, 0x14, 0x18, 0x18, 0x9, 0x9, 0x9, 0x9, 0x9, 0x9, 0x9, 0x9, 0x9, 0x9,
      0x18, 0x18, 0x19, 0x19, 0x19, 0x18, 0x18, 0x1, 0x1, 0x1, 0x1, 0x1, 0x1,
      0x1, 0x1, 0x1, 0x1, 0x1, 0x1, 0x1, 0x1, 0x1, 0x1, 0x1, 0x1, 0x1, 0x1,
      0x1, 0x1, 0x1, 0x1, 0x1, 0x1, 0x15, 0x18, 0x16, 0x1b, 0x17, 0x1b, 0x2,
      0x2, 0x2, 0x2, 0x2, 0x2, 0x2, 0x2, 0x2, 0x2, 0x2, 0x2, 0x2, 0x2, 0x2,
      0x2, 0x2, 0x2, 0x2, 0x2, 0x2, 0x2, 0x2, 0x2, 0x2, 0x2, 0x15, 0x19, 0x16,
      0x19, 0x10f, 0x10f, 0x10f, 0x10f, 0x10f, 0x10f, 0x10f, 0x10f, 0x10f,
      0x10f, 0x10f, 0x10f, 0x10f, 0x10f, 0x10f, 0x10f, 0x10f, 0x10f, 0x10f,
      0x10f, 0x10f, 0x10f, 0x10f, 0x10f, 0x10f, 0x10f, 0x10f, 0x10f, 0x10f,
      0x10f, 0x10f, 0x10f, 0x10f, 0xc
      // END GENERATED: [unicode-data-direct]
  )

  private val dataRanges: Array[Int] = Array(
      // BEGIN GENERATED: [unicode-data-ranges]
      0x5098, 0x511a, 0x531c, 0x53bb, 0x549c, 0x10005505, 0x559d, 0x5619,
      0x5690, 0x571c, 0x579b, 0x581c, 0x5899, 0x590b, 0x5a1b, 0x5a82, 0x5b18,
      0x40005b98, 0x5c1b, 0x5c8b, 0x10005d05, 0x5d9e, 0x5e0b, 0x5f98, 0x6001,
      0x6b99, 0x6c01, 0x6f82, 0x7b99, 0x7c02, 0x8021, 0x9c22, 0xa4a1, 0xbca2,
      0xbf82, 0xc081, 0xc1a1, 0xc3a2, 0xc501, 0xc602, 0xc701, 0xc922, 0xca21,
      0xcb81, 0xcc82, 0xce01, 0xcf22, 0xd021, 0xd3a2, 0xd5a1, 0xd7a2, 0xd901,
      0xda22, 0xdc21, 0xdd02, 0xdd85, 0xde21, 0xdf02, 0xe005, 0xe201, 0xe283,
      0xe322, 0xe403, 0xe4a1, 0xe583, 0xe622, 0xeea1, 0xf822, 0xf903, 0xf9a1,
      0xfb81, 0xfca1, 0x11a02, 0x11d01, 0x11e22, 0x11f21, 0x12022, 0x12201,
      0x123a1, 0x12802, 0x14a05, 0x14a82, 0x10015804, 0x15c84, 0x10016004,
      0x1611b, 0x16304, 0x1691b, 0x10017004, 0x1729b, 0x17604, 0x1769b,
      0x17704, 0x1779b, 0x18006, 0x1001a286, 0x1a306, 0x1b821, 0x1ba04,
      0x1ba9b, 0x1bb21, 0x1bc00, 0x1001bd04, 0x1bd82, 0x1bf18, 0x1bf81,
      0x1c000, 0x1c21b, 0x1c301, 0x4001c398, 0x1c401, 0x1c580, 0x1c601,
      0x1c680, 0x1c701, 0x1c822, 0x1c901, 0x1d100, 0x1d181, 0x1d602, 0x1e7a2,
      0x1e8a1, 0x1e981, 0x1ea82, 0x1ec21, 0x1f802, 0x1fa21, 0x1fb19, 0x1fba2,
      0x1fd21, 0x1fe22, 0x1ff01, 0x21802, 0x23021, 0x2411c, 0x24186, 0x24407,
      0x24521, 0x260a2, 0x267a1, 0x29800, 0x29881, 0x2ab80, 0x2ac84, 0x2ad18,
      0x2b002, 0x2c498, 0x2c514, 0x2c580, 0x2c69c, 0x2c79a, 0x2c800, 0x2c886,
      0x2d846, 0x2df14, 0x2dfc6, 0x2e018, 0x2e0c6, 0x2e198, 0x2e246, 0x2e318,
      0x2e3c6, 0x2e400, 0x2e805, 0x2f580, 0x2f785, 0x2f998, 0x2fa80, 0x30010,
      0x30319, 0x30498, 0x3059a, 0x30618, 0x3071c, 0x30846, 0x30d98, 0x30e10,
      0x30e98, 0x31005, 0x32004, 0x32085, 0x325c6, 0x32c06, 0x32cc6, 0x33009,
      0x33518, 0x33705, 0x33846, 0x33885, 0x36a18, 0x36a85, 0x36b46, 0x36e90,
      0x36f1c, 0x36f86, 0x370c6, 0x37284, 0x373c6, 0x3749c, 0x37506, 0x376c6,
      0x37705, 0x37809, 0x37d05, 0x37e9c, 0x37f85, 0x38018, 0x38700, 0x38790,
      0x38805, 0x388c6, 0x38905, 0x39846, 0x3a006, 0x3a580, 0x3a685, 0x3d346,
      0x3d885, 0x3d900, 0x3e009, 0x3e505, 0x3f586, 0x3fa04, 0x3fb1c, 0x3fb98,
      0x3fd04, 0x3fd80, 0x3fe86, 0x3ff1a, 0x40005, 0x40b46, 0x40c06, 0x40d04,
      0x40dc6, 0x41204, 0x412c6, 0x41404, 0x414c6, 0x41686, 0x41700, 0x41818,
      0x41f80, 0x42005, 0x42c86, 0x42e00, 0x42f18, 0x42f80, 0x43005, 0x43580,
      0x43805, 0x4441b, 0x44485, 0x44780, 0x44810, 0x44900, 0x44c06, 0x45005,
      0x46484, 0x46506, 0x46a46, 0x47006, 0x47110, 0x471c6, 0x47506, 0x47846,
      0x481c8, 0x48205, 0x49d46, 0x49dc8, 0x49e26, 0x49f48, 0x4a0c6, 0x4a4c8,
      0x4a686, 0x4a748, 0x4a825, 0x4a906, 0x4aac6, 0x4ac05, 0x4b146, 0x4b218,
      0x4b309, 0x4b818, 0x4b884, 0x4b905, 0x4c0c6, 0x4c148, 0x4c200, 0x4c285,
      0x4c680, 0x4c785, 0x4c880, 0x4c985, 0x4d480, 0x4d505, 0x4d880, 0x4d905,
      0x4d980, 0x4db05, 0x4dd00, 0x4de26, 0x4df48, 0x4e0c6, 0x4e280, 0x4e3c8,
      0x4e480, 0x4e5c8, 0x4e6a5, 0x4e780, 0x4ebc8, 0x4ec00, 0x4ee05, 0x4ef00,
      0x4ef85, 0x4f146, 0x4f200, 0x4f309, 0x4f805, 0x4f91a, 0x4fa0b, 0x4fd1c,
      0x4fd9a, 0x4fe05, 0x4fe98, 0x4ff06, 0x4ff80, 0x500c6, 0x501c8, 0x50200,
      0x50285, 0x50580, 0x50785, 0x50880, 0x50985, 0x51480, 0x51505, 0x51880,
      0x51905, 0x51a00, 0x51a85, 0x51b80, 0x51c05, 0x51d00, 0x51e06, 0x51e80,
      0x51f48, 0x520c6, 0x52180, 0x523c6, 0x52480, 0x525c6, 0x52686, 0x52700,
      0x528c6, 0x52900, 0x52c85, 0x52e80, 0x52f05, 0x52f80, 0x53309, 0x53846,
      0x53905, 0x53ac6, 0x53b18, 0x53b80, 0x540c6, 0x541c8, 0x54200, 0x54285,
      0x54700, 0x54785, 0x54900, 0x54985, 0x55480, 0x55505, 0x55880, 0x55905,
      0x55a00, 0x55a85, 0x55d00, 0x55e26, 0x55f48, 0x560c6, 0x56300, 0x563c6,
      0x564c8, 0x56500, 0x565c8, 0x56686, 0x56700, 0x56805, 0x56880, 0x57005,
      0x57146, 0x57200, 0x57309, 0x57818, 0x5789a, 0x57900, 0x57c85, 0x57d46,
      0x57e86, 0x58000, 0x580c6, 0x58148, 0x58200, 0x58285, 0x58680, 0x58785,
      0x58880, 0x58985, 0x59480, 0x59505, 0x59880, 0x59905, 0x59a00, 0x59a85,
      0x59d00, 0x59e26, 0x59f48, 0x59fc6, 0x5a048, 0x5a0c6, 0x5a280, 0x5a3c8,
      0x5a480, 0x5a5c8, 0x5a686, 0x5a700, 0x5aa86, 0x5ab46, 0x5abc8, 0x5ac00,
      0x5ae05, 0x5af00, 0x5af85, 0x5b146, 0x5b200, 0x5b309, 0x5b81c, 0x5b885,
      0x5b90b, 0x5bc00, 0x5c146, 0x5c185, 0x5c200, 0x5c285, 0x5c580, 0x5c705,
      0x5c880, 0x5c905, 0x5cb00, 0x5cc85, 0x5cd80, 0x5ce05, 0x5ce80, 0x5cf05,
      0x5d000, 0x5d185, 0x5d280, 0x5d405, 0x5d580, 0x5d705, 0x5dd00, 0x5df48,
      0x5e046, 0x5e0c8, 0x5e180, 0x5e348, 0x5e480, 0x5e548, 0x5e686, 0x5e700,
      0x5e805, 0x5e880, 0x5ebc8, 0x5ec00, 0x5f309, 0x5f80b, 0x5f99c, 0x5fc9a,
      0x5fd1c, 0x5fd80, 0x60046, 0x600c8, 0x60246, 0x60285, 0x60680, 0x60705,
      0x60880, 0x60905, 0x61480, 0x61505, 0x61d00, 0x61e26, 0x61f46, 0x620c8,
      0x62280, 0x62346, 0x62480, 0x62546, 0x62686, 0x62700, 0x62ac6, 0x62b80,
      0x62c05, 0x62d80, 0x62e85, 0x62f00, 0x63005, 0x63146, 0x63200, 0x63309,
      0x63800, 0x63b98, 0x63c0b, 0x63f9c, 0x64005, 0x640c6, 0x64148, 0x64218,
      0x64285, 0x64680, 0x64705, 0x64880, 0x64905, 0x65480, 0x65505, 0x65a00,
      0x65a85, 0x65d00, 0x65e26, 0x65f48, 0x65fc6, 0x66048, 0x66280, 0x66346,
      0x663c8, 0x66480, 0x66548, 0x66646, 0x66686, 0x66700, 0x66ac8, 0x66b80,
      0x66e85, 0x66f80, 0x67005, 0x67146, 0x67200, 0x67309, 0x67800, 0x67885,
      0x679c8, 0x67a00, 0x68046, 0x68148, 0x68205, 0x68680, 0x68705, 0x68880,
      0x68905, 0x69d86, 0x69e85, 0x69f48, 0x6a0c6, 0x6a280, 0x6a348, 0x6a480,
      0x6a548, 0x6a6a5, 0x6a79c, 0x6a800, 0x6aa05, 0x6abc8, 0x6ac0b, 0x6af85,
      0x6b146, 0x6b200, 0x6b309, 0x6b80b, 0x6bc9c, 0x6bd05, 0x6c000, 0x6c0c6,
      0x6c148, 0x6c200, 0x6c285, 0x6cb80, 0x6cd05, 0x6d900, 0x6d985, 0x6de00,
      0x6de85, 0x6df00, 0x6e005, 0x6e380, 0x6e506, 0x6e580, 0x6e7c8, 0x6e946,
      0x6ea80, 0x6eb46, 0x6eb80, 0x6ec48, 0x6f000, 0x6f309, 0x6f800, 0x6f948,
      0x6fa18, 0x6fa80, 0x70085, 0x718c6, 0x71905, 0x71a46, 0x71d80, 0x71f9a,
      0x72005, 0x72304, 0x72386, 0x726c6, 0x72706, 0x72798, 0x72809, 0x72d18,
      0x72e00, 0x74085, 0x74180, 0x74205, 0x74280, 0x74305, 0x74580, 0x74605,
      0x75200, 0x75285, 0x75300, 0x75385, 0x758c6, 0x75905, 0x75a46, 0x75d06,
      0x75dc6, 0x75e85, 0x75f00, 0x76005, 0x76280, 0x76304, 0x76380, 0x76406,
      0x766c6, 0x76706, 0x76780, 0x76809, 0x76d00, 0x76e05, 0x77000, 0x78005,
      0x7809c, 0x78218, 0x7899c, 0x78a18, 0x78a9c, 0x78c06, 0x78d1c, 0x79009,
      0x7950b, 0x79a1c, 0x79a86, 0x79b1c, 0x79b86, 0x79c1c, 0x79c86, 0x79d35,
      0x79f08, 0x7a005, 0x7a400, 0x7a485, 0x7b680, 0x7b8c6, 0x7bfc8, 0x7c046,
      0x7c206, 0x7c298, 0x7c306, 0x7c405, 0x7c6c6, 0x7cc00, 0x7ccc6, 0x7de80,
      0x7df1c, 0x7e306, 0x7e39c, 0x7e680, 0x7e71c, 0x7e818, 0x7ea9c, 0x7ec98,
      0x7ed80, 0x80005, 0x815c8, 0x816c6, 0x818c8, 0x81946, 0x81b86, 0x81c48,
      0x81c86, 0x81dc8, 0x81ec6, 0x81f85, 0x82009, 0x82518, 0x82805, 0x82b48,
      0x82c46, 0x82d05, 0x82f46, 0x83085, 0x83148, 0x83285, 0x833c8, 0x83705,
      0x838c6, 0x83a85, 0x84146, 0x841c8, 0x842c6, 0x843c8, 0x846c6, 0x84705,
      0x847c8, 0x84809, 0x84d48, 0x84ec6, 0x84f1c, 0x85001, 0x86300, 0x86381,
      0x86400, 0x86681, 0x86700, 0x86802, 0x87d98, 0x10087e04, 0x87e82,
      0x88005, 0x92480, 0x92505, 0x92700, 0x92805, 0x92b80, 0x92c05, 0x92c80,
      0x92d05, 0x92f00, 0x93005, 0x94480, 0x94505, 0x94700, 0x94805, 0x95880,
      0x95905, 0x95b00, 0x95c05, 0x95f80, 0x96005, 0x96080, 0x96105, 0x96300,
      0x96405, 0x96b80, 0x96c05, 0x98880, 0x98905, 0x98b00, 0x98c05, 0x9ad80,
      0x9ae86, 0x9b018, 0x4009b48b, 0x9b90b, 0x9be80, 0x9c005, 0x9c81c,
      0x9cd00, 0x9d001, 0x9fb00, 0x9fc02, 0x9ff00, 0xa0014, 0xa0085, 0xb369c,
      0xb3718, 0xb3785, 0xb400c, 0xb4085, 0xb4db6, 0xb4e80, 0xb5005, 0xb7598,
      0xb770a, 0xb7885, 0xb7c80, 0xb8005, 0xb8946, 0xb8a06, 0xb8a88, 0xb8b00,
      0xb8f85, 0xb9946, 0xb9a08, 0xb9a98, 0xb9b80, 0xba005, 0xba946, 0xbaa00,
      0xbb005, 0xbb680, 0xbb705, 0xbb880, 0xbb946, 0xbba00, 0xbc005, 0xbda06,
      0xbdb48, 0xbdbc6, 0xbdf48, 0xbe346, 0xbe3c8, 0xbe486, 0xbea18, 0xbeb84,
      0xbec18, 0xbed9a, 0xbee25, 0xbef00, 0xbf009, 0xbf500, 0xbf80b, 0xbfd00,
      0xc0018, 0xc0314, 0xc0398, 0xc0586, 0xc0710, 0xc0786, 0xc0809, 0xc0d00,
      0xc1005, 0xc2184, 0xc2205, 0xc3c80, 0xc4005, 0x800c42c6, 0xc4385,
      0xc54c6, 0xc5505, 0xc5580, 0xc5805, 0xc7b00, 0xc8005, 0xc8f80, 0xc9046,
      0xc91c8, 0xc93c6, 0xc94c8, 0xc9600, 0xc9848, 0xc9946, 0xc99c8, 0xc9c86,
      0xc9e00, 0xca01c, 0xca080, 0xca218, 0xca309, 0xca805, 0xcb700, 0xcb805,
      0xcba80, 0xcc005, 0xcd600, 0xcd805, 0xce500, 0xce809, 0x400ced0b,
      0xced80, 0xcef1c, 0xd0005, 0xd0bc6, 0xd0cc8, 0xd0dc6, 0xd0e00, 0xd0f18,
      0xd1005, 0xd2ac8, 0xd2b46, 0xd2bc8, 0xd2c46, 0xd2f80, 0xd3006, 0xd30c8,
      0xd3146, 0xd31c8, 0xd32c6, 0xd36c8, 0xd39c6, 0xd3a86, 0xd3e80, 0xd3f86,
      0xd4009, 0xd4500, 0xd4809, 0xd4d00, 0xd5018, 0xd5384, 0xd5418, 0xd5700,
      0xd5806, 0xd5f07, 0xd5fc6, 0xd6086, 0xd6646, 0xd6780, 0xd8046, 0xd8248,
      0xd8285, 0xd9a06, 0xd9ac8, 0xd9b46, 0xd9dc8, 0xd9e46, 0xd9ec8, 0xda146,
      0xda1c8, 0xda208, 0xda285, 0xda680, 0xda809, 0xdad18, 0xdb09c, 0xdb586,
      0xdba1c, 0xdbe98, 0xdbf80, 0xdc046, 0xdc148, 0xdc185, 0xdd0c8, 0xdd146,
      0xdd348, 0xdd446, 0xdd508, 0xdd586, 0xdd646, 0xdd705, 0xdd809, 0xddd05,
      0xdf306, 0xdf3c8, 0xdf446, 0xdf548, 0xdf6c6, 0xdf748, 0xdf7c6, 0xdf908,
      0xdfa00, 0xdfe18, 0xe0005, 0xe1248, 0xe1646, 0xe1a48, 0xe1b46, 0xe1b86,
      0xe1c00, 0xe1d98, 0xe2009, 0xe2500, 0xe2685, 0xe2809, 0xe2d05, 0xe3c04,
      0xe3f18, 0xe4002, 0xe4480, 0xe4801, 0xe5d80, 0xe5e81, 0xe6018, 0xe6400,
      0xe6806, 0xe6998, 0xe6a06, 0xe7088, 0xe7106, 0xe7485, 0xe76a5, 0xe7785,
      0xe7a26, 0xe7b05, 0xe7b88, 0xe7c06, 0xe7d05, 0xe7d80, 0xe8002,
      0x100e9604, 0xeb582, 0x100ebc04, 0xebc82, 0x100ecd84, 0xee006, 0xef3c6,
      0xefa86, 0xf0021, 0xf4b02, 0xf4f21, 0xf8002, 0xf8401, 0xf8802, 0xf8b00,
      0xf8c01, 0xf8f00, 0xf9002, 0xf9401, 0xf9802, 0xf9c01, 0xfa002, 0xfa300,
      0xfa401, 0xfa700, 0xfa802, 0xfac00, 0xfac81, 0xfad00, 0xfad81, 0xfae00,
      0xfae81, 0xfaf00, 0xfafa2, 0xfb082, 0xfb401, 0xfb802, 0xfbf00, 0xfc002,
      0xfc403, 0xfc802, 0xfcc03, 0xfd002, 0xfd403, 0xfd802, 0xfda80, 0xfdb02,
      0xfdc01, 0xfde03, 0xfde9b, 0xfdf02, 0xfdf9b, 0xfe102, 0xfe280, 0xfe302,
      0xfe401, 0xfe603, 0xfe69b, 0xfe802, 0xfea00, 0xfeb02, 0xfec01, 0xfee00,
      0xfee9b, 0xff002, 0xff401, 0xff69b, 0xff800, 0xff902, 0xffa80, 0xffb02,
      0xffc01, 0xffe03, 0xffe9b, 0xfff80, 0x10000c, 0x100590, 0x100814,
      0x100b18, 0x100c3d, 0x100d15, 0x100d9d, 0x100e9e, 0x100f15, 0x100f9d,
      0x101018, 0x10142d, 0x101510, 0x10178c, 0x101818, 0x101cbe, 0x101d98,
      0x101f97, 0x102098, 0x102219, 0x1022b6, 0x102398, 0x102919, 0x102998,
      0x102a17, 0x102a98, 0x102f8c, 0x103010, 0x103280, 0x103310, 0x10380b,
      0x10103884, 0x103900, 0x103a0b, 0x103d19, 0x103eb6, 0x10103f84, 0x10400b,
      0x104519, 0x1046b6, 0x104780, 0x10104804, 0x104e80, 0x10501a, 0x106080,
      0x106806, 0x106e87, 0x107086, 0x107107, 0x107286, 0x107880, 0x10801c,
      0x108101, 0x10819c, 0x108381, 0x10841c, 0x108522, 0x108601, 0x108702,
      0x108801, 0x108982, 0x108a1c, 0x108a81, 0x108b1c, 0x80108c19, 0x108c81,
      0x108f1c, 0x109201, 0x10929c, 0x109301, 0x10939c, 0x109401, 0x10949c,
      0x109501, 0x8010971c, 0x1097a1, 0x109881, 0x109a02, 0x109a85, 0x109c82,
      0x109d1c, 0x109e02, 0x109f01, 0x10a019, 0x10a2a2, 0x10a382, 0x10a51c,
      0x10a599, 0x10a61c, 0x10a702, 0x10a79c, 0x10a80b, 0x2010b00a, 0x1010b80a,
      0x10c00a, 0x10c1a2, 0x10c28a, 0x10c48b, 0x10c51c, 0x10c600, 0x10c819,
      0x10ca9c, 0x10cd19, 0x10ce1c, 0x10d019, 0x10d09c, 0x10d199, 0x10d21c,
      0x10d319, 0x10d39c, 0x10d719, 0x10d79c, 0x10e719, 0x10e81c, 0x10e919,
      0x10e99c, 0x10ea19, 0x10ea9c, 0x10fa19, 0x11801c, 0x118435, 0x11861c,
      0x119019, 0x11911c, 0x1194b6, 0x11959c, 0x11be19, 0x11be9c, 0x11cd99,
      0x11da1c, 0x11ee19, 0x11f11c, 0x121380, 0x12201c, 0x122580, 0x12300b,
      0x124e1c, 0x20125b1c, 0x1012681c, 0x12750b, 0x12801c, 0x12db99, 0x12dc1c,
      0x12e099, 0x12e11c, 0x12fc19, 0x13001c, 0x133799, 0x13381c, 0x13b435,
      0x13bb0b, 0x13ca1c, 0x13e019, 0x13e2b6, 0x13e399, 0x13f335, 0x13f819,
      0x14001c, 0x148019, 0x14c1b6, 0x14cc99, 0x14ec35, 0x14ee19, 0x14fe35,
      0x14ff19, 0x15801c, 0x159819, 0x15a29c, 0x15a399, 0x15a69c, 0x15ba00,
      0x15bb1c, 0x15cb00, 0x15cb9c, 0x160001, 0x161802, 0x163021, 0x163181,
      0x163282, 0x1633a2, 0x163701, 0x1638a1, 0x163a22, 0x163b82, 0x10163e04,
      0x163f01, 0x1640a1, 0x167202, 0x16729c, 0x1675a2, 0x167786, 0x167921,
      0x167a00, 0x167c98, 0x167e8b, 0x167f18, 0x168002, 0x169300, 0x169382,
      0x169400, 0x169682, 0x169700, 0x169805, 0x16b400, 0x16b784, 0x16b818,
      0x16b880, 0x16bfa5, 0x16c085, 0x16cb80, 0x16d005, 0x16d380, 0x16d405,
      0x16d780, 0x16d805, 0x16db80, 0x16dc05, 0x16df80, 0x16e005, 0x16e380,
      0x16e405, 0x16e780, 0x16e805, 0x16eb80, 0x16ec05, 0x16ef80, 0x16f046,
      0x170018, 0x17013d, 0x170318, 0x1704be, 0x170598, 0x17063d, 0x170718,
      0x170b94, 0x170c18, 0x170d14, 0x170d98, 0x170e3d, 0x170f18, 0x17103d,
      0x171135, 0x171518, 0x171784, 0x171818, 0x171d14, 0x171e18, 0x172014,
      0x172098, 0x172115, 0x172198, 0x17281c, 0x172918, 0x172ab6, 0x172e94,
      0x172f00, 0x17401c, 0x174d00, 0x174d9c, 0x177a00, 0x17801c, 0x17eb00,
      0x17f81c, 0x17fe00, 0x18000c, 0x180098, 0x18021c, 0x180284, 0x180305,
      0x18038a, 0x180435, 0x18091c, 0x180a35, 0x180e14, 0x180eb6, 0x180f96,
      0x18101c, 0x18108a, 0x181506, 0x181708, 0x181814, 0x181884, 0x181b1c,
      0x181c0a, 0x181d84, 0x181e05, 0x181e98, 0x181f1c, 0x182000, 0x182085,
      0x184b80, 0x184c86, 0x80184d9b, 0x184e84, 0x184f85, 0x185014, 0x185085,
      0x187d98, 0x187e04, 0x187f85, 0x188000, 0x188285, 0x189800, 0x189885,
      0x18c780, 0x18c81c, 0x18c90b, 0x18cb1c, 0x18d005, 0x18e01c, 0x18f200,
      0x18f805, 0x19001c, 0x190f80, 0x19100b, 0x19151c, 0x19240b, 0x19281c,
      0x19288b, 0x19301c, 0x19400b, 0x19451c, 0x19588b, 0x19601c, 0x1a0005,
      0x26e01c, 0x270005, 0x500a84, 0x500b05, 0x524680, 0x52481c, 0x526380,
      0x526805, 0x527c04, 0x527f18, 0x528005, 0x530604, 0x530698, 0x530805,
      0x531009, 0x531505, 0x531600, 0x532021, 0x533725, 0x533807, 0x533998,
      0x533a46, 0x533e06, 0x533f18, 0x533f84, 0x534021, 0x10534e04, 0x534f46,
      0x535005, 0x53730a, 0x537806, 0x537918, 0x537c00, 0x53801b, 0x538b84,
      0x53901b, 0x539121, 0x539802, 0x539921, 0x1053b804, 0x53b882, 0x53bca2,
      0x53bf21, 0x53c404, 0x53c49b, 0x53c5a2, 0x53c785, 0x53c821, 0x53ca02,
      0x53cb21, 0x53d581, 0x53d7a1, 0x53d881, 0x53daa1, 0x53e281, 0x53e422,
      0x53e580, 0x53e821, 0x53e900, 0x53e982, 0x53ea00, 0x53eaa1, 0x53ed00,
      0x1053f904, 0x53faa2, 0x53fb85, 0x1053fc04, 0x53fd02, 0x53fd85, 0x540146,
      0x540185, 0x540326, 0x540405, 0x5405c6, 0x540605, 0x5411c8, 0x5412c6,
      0x5413c8, 0x54141c, 0x541606, 0x541680, 0x54180b, 0x541b1c, 0x541c1a,
      0x541c9c, 0x541d00, 0x542005, 0x543a18, 0x543c00, 0x544048, 0x544105,
      0x545a48, 0x546206, 0x5462c6, 0x546300, 0x546718, 0x546809, 0x546d00,
      0x547006, 0x547905, 0x547c18, 0x547d85, 0x547e18, 0x547e85, 0x547fc6,
      0x548009, 0x548505, 0x549346, 0x549586, 0x549718, 0x549805, 0x54a3c6,
      0x54a948, 0x54a988, 0x54aa00, 0x54af98, 0x54b005, 0x54be80, 0x54c046,
      0x54c1c8, 0x54c205, 0x54d986, 0x54da48, 0x54db46, 0x54dd48, 0x54de46,
      0x54df48, 0x54e008, 0x54e098, 0x54e700, 0x54e784, 0x54e809, 0x54ed00,
      0x54ef18, 0x54f005, 0x54f2c6, 0x54f304, 0x54f385, 0x54f809, 0x54fd05,
      0x54ff80, 0x550005, 0x5514c6, 0x5517c8, 0x5518c6, 0x5519c8, 0x551ac6,
      0x551b80, 0x552005, 0x5521c6, 0x552205, 0x552646, 0x5526c8, 0x552700,
      0x552809, 0x552d00, 0x552e18, 0x553005, 0x553804, 0x553885, 0x553b9c,
      0x553d05, 0x553dc8, 0x553e46, 0x553ec8, 0x553f05, 0x555846, 0x555885,
      0x555946, 0x555a85, 0x555bc6, 0x555c85, 0x555f46, 0x555fa5, 0x556180,
      0x556d85, 0x556e84, 0x556f18, 0x557005, 0x5575c8, 0x557646, 0x557748,
      0x557818, 0x557905, 0x557984, 0x557ac8, 0x557b06, 0x557b80, 0x558085,
      0x558380, 0x558485, 0x558780, 0x558885, 0x558b80, 0x559005, 0x559380,
      0x559405, 0x559780, 0x559802, 0x55ad9b, 0x1055ae04, 0x55b002, 0x1055b484,
      0x55b51b, 0x55b600, 0x55b802, 0x55e005, 0x55f1c8, 0x55f2c6, 0x55f348,
      0x55f446, 0x55f4c8, 0x55f598, 0x55f608, 0x55f686, 0x55f700, 0x55f809,
      0x55fd00, 0x560005, 0x6bd200, 0x6bd805, 0x6be380, 0x6be585, 0x6bfe00,
      0x6c0013, 0x700012, 0x7c8005, 0x7d3700, 0x7d3805, 0x7d6d00, 0x7d8002,
      0x7d8380, 0x7d8982, 0x7d8c00, 0x7d8e85, 0x7d8f46, 0x7d8f85, 0x7d9499,
      0x7d9505, 0x7d9b80, 0x7d9c05, 0x7d9e80, 0x7d9f05, 0x7d9f80, 0x7da005,
      0x7da100, 0x7da185, 0x7da280, 0x7da305, 0x7dd91b, 0x7de180, 0x7de985,
      0x7e9f36, 0x7ea01c, 0x7ea805, 0x7ec800, 0x7ec905, 0x7ee400, 0x7ee79c,
      0x7ee800, 0x7ef805, 0x7efe1a, 0x7efe9c, 0x7f0006, 0x7f0818, 0x7f0bb6,
      0x7f0c98, 0x7f0d00, 0x7f1006, 0x7f1818, 0x7f1894, 0x7f1997, 0x7f1ab6,
      0x7f2298, 0x7f23b6, 0x7f2498, 0x7f2697, 0x7f2818, 0x7f2980, 0x7f2a18,
      0x7f2c14, 0x7f2cb6, 0x7f2f98, 0x7f3119, 0x7f3194, 0x7f3219, 0x7f3380,
      0x7f3418, 0x7f349a, 0x7f3518, 0x7f3600, 0x7f3805, 0x7f3a80, 0x7f3b05,
      0x7f7e80, 0x7f7f90, 0x7f8000, 0x7f8098, 0x7f821a, 0x7f8298, 0x7f8435,
      0x7f8518, 0x7f8599, 0x7f8618, 0x7f8694, 0x7f8718, 0x7f8809, 0x7f8d18,
      0x7f8e19, 0x7f8f98, 0x7f9081, 0x7f9d95, 0x7f9e18, 0x7f9e96, 0x7f9f1b,
      0x7f9f97, 0x7fa01b, 0x7fa082, 0x7fad95, 0x7fae19, 0x7fae96, 0x7faf19,
      0x7fafb6, 0x7fb098, 0x7fb135, 0x7fb218, 0x7fb305, 0x7fb804, 0x7fb885,
      0x7fcf04, 0x7fd005, 0x7fdf80, 0x7fe105, 0x7fe400, 0x7fe505, 0x7fe800,
      0x7fe905, 0x7fec00, 0x7fed05, 0x7fee80, 0x7ff01a, 0x7ff119, 0x7ff19b,
      0x7ff21c, 0x7ff29a, 0x7ff380, 0x7ff41c, 0x7ff499, 0x7ff69c, 0x7ff780,
      0x7ffc90, 0x7ffe1c, 0x7fff00, 0x800005, 0x800600, 0x800685, 0x801380,
      0x801405, 0x801d80, 0x801e05, 0x801f00, 0x801f85, 0x802700, 0x802805,
      0x802f00, 0x804005, 0x807d80, 0x808018, 0x808180, 0x80838b, 0x809a00,
      0x809b9c, 0x80a00a, 0x80ba8b, 0x80bc9c, 0x80c50b, 0x80c61c, 0x80c780,
      0x80c81c, 0x80ce80, 0x80d01c, 0x80d080, 0x80e81c, 0x80fe86, 0x80ff00,
      0x814005, 0x814e80, 0x815005, 0x816880, 0x817006, 0x81708b, 0x817e00,
      0x818005, 0x81900b, 0x819200, 0x819685, 0x81a08a, 0x81a105, 0x81a50a,
      0x81a580, 0x81a805, 0x81bb46, 0x81bd80, 0x81c005, 0x81cf00, 0x81cf98,
      0x81d005, 0x81e200, 0x81e405, 0x81e818, 0x81e88a, 0x81eb00, 0x820001,
      0x821402, 0x822805, 0x824f00, 0x825009, 0x825500, 0x825801, 0x826a00,
      0x826c02, 0x827e00, 0x828005, 0x829400, 0x829805, 0x82b200, 0x82b798,
      0x82b801, 0x82bd80, 0x82be01, 0x82c580, 0x82c601, 0x82c980, 0x82ca01,
      0x82cb00, 0x82cb82, 0x82d100, 0x82d182, 0x82d900, 0x82d982, 0x82dd00,
      0x82dd82, 0x82de80, 0x830005, 0x839b80, 0x83a005, 0x83ab00, 0x83b005,
      0x83b400, 0x1083c004, 0x83c084, 0x1083c184, 0x83c300, 0x1083c384,
      0x83d880, 0x1083d904, 0x83dd80, 0x840005, 0x840300, 0x840405, 0x840480,
      0x840505, 0x841b00, 0x841b85, 0x841c80, 0x841e05, 0x841e80, 0x841f85,
      0x842b00, 0x842b98, 0x842c0b, 0x843005, 0x843b9c, 0x843c8b, 0x844005,
      0x844f80, 0x84538b, 0x845800, 0x847005, 0x847980, 0x847a05, 0x847b00,
      0x847d8b, 0x848005, 0x848b0b, 0x848e00, 0x848f98, 0x849005, 0x849d00,
      0x849f98, 0x84a000, 0x84c005, 0x84dc00, 0x84de0b, 0x84df05, 0x84e00b,
      0x84e800, 0x84e90b, 0x850005, 0x8500c6, 0x850200, 0x8502c6, 0x850380,
      0x850646, 0x850805, 0x850a00, 0x850a85, 0x850c00, 0x850c85, 0x851b00,
      0x851c06, 0x851d80, 0x851f86, 0x85200b, 0x852480, 0x852818, 0x852c80,
      0x853005, 0x853e8b, 0x853f98, 0x854005, 0x854e8b, 0x855000, 0x856005,
      0x85641c, 0x856485, 0x857286, 0x857380, 0x85758b, 0x857818, 0x857b80,
      0x858005, 0x859b00, 0x859c98, 0x85a005, 0x85ab00, 0x85ac0b, 0x85b005,
      0x85b980, 0x85bc0b, 0x85c005, 0x85c900, 0x85cc98, 0x85ce80, 0x85d48b,
      0x85d800, 0x860005, 0x862480, 0x864001, 0x865980, 0x866002, 0x867980,
      0x867d0b, 0x868005, 0x869246, 0x869400, 0x869809, 0x869d00, 0x87300b,
      0x873f80, 0x874005, 0x875500, 0x8755c6, 0x875694, 0x875700, 0x875805,
      0x875900, 0x877e86, 0x878005, 0x878e8b, 0x879385, 0x879400, 0x879805,
      0x87a306, 0x87a88b, 0x87aa98, 0x87ad00, 0x87b805, 0x87c106, 0x87c318,
      0x87c500, 0x87d805, 0x87e28b, 0x87e600, 0x87f005, 0x87fb80, 0x880048,
      0x8800c6, 0x880148, 0x880185, 0x881c46, 0x882306, 0x882398, 0x882700,
      0x88290b, 0x883309, 0x883826, 0x883905, 0x8839c6, 0x883a85, 0x883b00,
      0x883f86, 0x884046, 0x884148, 0x884185, 0x885848, 0x8859c6, 0x885bc8,
      0x885c86, 0x885d98, 0x885e90, 0x885f18, 0x886146, 0x886180, 0x886690,
      0x886700, 0x886805, 0x887480, 0x887809, 0x887d00, 0x888046, 0x888185,
      0x8893c6, 0x889648, 0x8896c6, 0x889986, 0x889a80, 0x889b09, 0x88a018,
      0x88a205, 0x88a2c8, 0x88a385, 0x88a400, 0x88a805, 0x88b986, 0x88ba18,
      0x88bb05, 0x88bb80, 0x88c046, 0x88c148, 0x88c185, 0x88d9c8, 0x88db46,
      0x88dfc8, 0x88e008, 0x88e085, 0x88e298, 0x88e486, 0x88e698, 0x88e748,
      0x88e7c6, 0x88e809, 0x88ed05, 0x88ed98, 0x88ee05, 0x88ee98, 0x88f000,
      0x88f08b, 0x88fa80, 0x890005, 0x890900, 0x890985, 0x891648, 0x8917c6,
      0x891948, 0x891a46, 0x891a88, 0x891b06, 0x891bc6, 0x891c18, 0x891f46,
      0x891f85, 0x8920c6, 0x892100, 0x894005, 0x894380, 0x894405, 0x894480,
      0x894505, 0x894700, 0x894785, 0x894f00, 0x894f85, 0x895498, 0x895500,
      0x895805, 0x896fc6, 0x897048, 0x8971c6, 0x897486, 0x897580, 0x897809,
      0x897d00, 0x898046, 0x898148, 0x898200, 0x898285, 0x898680, 0x898785,
      0x898880, 0x898985, 0x899480, 0x899505, 0x899880, 0x899905, 0x899a00,
      0x899a85, 0x899d00, 0x899d86, 0x899e85, 0x899f48, 0x89a046, 0x89a0c8,
      0x89a280, 0x89a3c8, 0x89a480, 0x89a5c8, 0x89a688, 0x89a700, 0x89a805,
      0x89a880, 0x89abc8, 0x89ac00, 0x89ae85, 0x89b148, 0x89b200, 0x89b306,
      0x89b680, 0x89b806, 0x89ba80, 0x8a0005, 0x8a1ac8, 0x8a1c46, 0x8a2048,
      0x8a2106, 0x8a21c6, 0x8a22c8, 0x8a2326, 0x8a2405, 0x8a2598, 0x8a2809,
      0x8a2d18, 0x8a2e00, 0x8a2e98, 0x8a2f26, 0x8a3005, 0x8a3100, 0x8a4005,
      0x8a5848, 0x8a59c6, 0x8a5cc8, 0x8a5d46, 0x8a5dc8, 0x8a5fc6, 0x8a60c8,
      0x8a6106, 0x8a6205, 0x8a6318, 0x8a6385, 0x8a6400, 0x8a6809, 0x8a6d00,
      0x8ac005, 0x8ad7c8, 0x8ad946, 0x8adb00, 0x8adc48, 0x8ade46, 0x8adf48,
      0x8adf86, 0x8ae098, 0x8aec05, 0x8aee46, 0x8aef00, 0x8b0005, 0x8b1848,
      0x8b19c6, 0x8b1dc8, 0x8b1ec6, 0x8b1f48, 0x8b1f86, 0x8b2046, 0x8b2098,
      0x8b2205, 0x8b2280, 0x8b2809, 0x8b2d00, 0x8b3018, 0x8b3680, 0x8b4005,
      0x8b55c6, 0x8b5648, 0x8b56c6, 0x8b5748, 0x8b5846, 0x8b5b08, 0x8b5ba5,
      0x8b5c98, 0x8b5d00, 0x8b6009, 0x8b6500, 0x8b8005, 0x8b8d80, 0x8b8ec6,
      0x8b9048, 0x8b9146, 0x8b9348, 0x8b93c6, 0x8b9586, 0x8b9600, 0x8b9809,
      0x8b9d0b, 0x8b9e18, 0x8b9f9c, 0x8ba005, 0x8ba380, 0x8c0005, 0x8c1648,
      0x8c17c6, 0x8c1c48, 0x8c1c86, 0x8c1d98, 0x8c1e00, 0x8c5001, 0x8c6002,
      0x8c7009, 0x8c750b, 0x8c7980, 0x8c7f85, 0x8c8380, 0x8c8485, 0x8c8500,
      0x8c8605, 0x8c8a00, 0x8c8a85, 0x8c8b80, 0x8c8c05, 0x8c9848, 0x8c9b00,
      0x8c9bc8, 0x8c9c80, 0x8c9dc6, 0x8c9e88, 0x8c9f26, 0x8ca048, 0x8ca085,
      0x8ca148, 0x8ca186, 0x8ca218, 0x8ca380, 0x8ca809, 0x8cad00, 0x8cd005,
      0x8cd400, 0x8cd505, 0x8ce8c8, 0x8cea46, 0x8cec00, 0x8ced46, 0x8cee48,
      0x8cf026, 0x8cf118, 0x8cf185, 0x8cf248, 0x8cf280, 0x8d0005, 0x8d00c6,
      0x8d0585, 0x8d1986, 0x8d1ac6, 0x8d1cc8, 0x8d1d05, 0x8d1dc6, 0x8d1f98,
      0x8d2386, 0x8d2400, 0x8d2805, 0x8d28c6, 0x8d2bc8, 0x8d2cc6, 0x8d2e05,
      0x8d4546, 0x8d4bc8, 0x8d4c06, 0x8d4d18, 0x8d4e85, 0x8d4f18, 0x8d5180,
      0x8d5805, 0x8d7c80, 0x8d8018, 0x8d8500, 0x8e0005, 0x8e0480, 0x8e0505,
      0x8e17c8, 0x8e1846, 0x8e1b80, 0x8e1c46, 0x8e1f48, 0x8e1fa5, 0x8e2098,
      0x8e2300, 0x8e2809, 0x8e2d0b, 0x8e3680, 0x8e3818, 0x8e3905, 0x8e4800,
      0x8e4946, 0x8e5400, 0x8e54c8, 0x8e5546, 0x8e58c8, 0x8e5946, 0x8e5a48,
      0x8e5ac6, 0x8e5b80, 0x8e8005, 0x8e8380, 0x8e8405, 0x8e8500, 0x8e8585,
      0x8e98c6, 0x8e9b80, 0x8e9d46, 0x8e9d80, 0x8e9e46, 0x8e9f00, 0x8e9fc6,
      0x8ea106, 0x8ea1c6, 0x8ea206, 0x8ea305, 0x8ea3c6, 0x8ea400, 0x8ea809,
      0x8ead00, 0x8eb005, 0x8eb300, 0x8eb385, 0x8eb480, 0x8eb505, 0x8ec548,
      0x8ec780, 0x8ec846, 0x8ec900, 0x8ec9c8, 0x8ecac6, 0x8ecb48, 0x8ecba5,
      0x8ecc80, 0x8ed009, 0x8ed500, 0x8f7005, 0x8f79c6, 0x8f7ac8, 0x8f7b98,
      0x8f7c80, 0x8f8046, 0x8f8105, 0x8f81c8, 0x8f8205, 0x8f8880, 0x8f8905,
      0x8f9a48, 0x8f9b46, 0x8f9d80, 0x8f9f48, 0x8fa046, 0x8fa088, 0x8fa106,
      0x8fa198, 0x8fa809, 0x8fad00, 0x8fd805, 0x8fd880, 0x8fe00b, 0x8fea9c,
      0x8fee9a, 0x8ff09c, 0x8ff900, 0x8fff98, 0x900005, 0x91cd00, 0x92000a,
      0x923780, 0x923818, 0x923a80, 0x924005, 0x92a200, 0x97c805, 0x97f898,
      0x97f980, 0x980005, 0x9a1810, 0x9a2026, 0x9a2105, 0x9a2386, 0x9a2b00,
      0xa20005, 0xa32380, 0xb40005, 0xb51c80, 0xb52005, 0xb52f80, 0xb53009,
      0xb53500, 0xb53718, 0xb53805, 0xb55f80, 0xb56009, 0xb56500, 0xb56805,
      0xb57700, 0xb57806, 0xb57a98, 0xb57b00, 0xb58005, 0xb59806, 0xb59b98,
      0xb59e1c, 0xb5a004, 0xb5a218, 0xb5a29c, 0xb5a300, 0xb5a809, 0xb5ad00,
      0xb5ad8b, 0xb5b100, 0xb5b185, 0xb5bc00, 0xb5be85, 0xb5c800, 0xb72001,
      0xb73002, 0xb7400b, 0xb74b98, 0xb74d80, 0xb78005, 0xb7a580, 0xb7a7c6,
      0xb7a805, 0xb7a8c8, 0xb7c400, 0xb7c7c6, 0xb7c984, 0xb7d000, 0xb7f004,
      0xb7f118, 0xb7f184, 0xb7f206, 0xb7f280, 0xb7f848, 0xb7f900, 0xb80005,
      0xc3fc00, 0xc40005, 0xc66b00, 0xc68005, 0xc68480, 0xd7f804, 0xd7fa00,
      0xd7fa84, 0xd7fe00, 0xd7fe84, 0xd7ff80, 0xd80005, 0xd89180, 0xd89905,
      0xd89980, 0xd8a805, 0xd8a980, 0xd8aa85, 0xd8ab00, 0xd8b205, 0xd8b400,
      0xd8b805, 0xd97e00, 0xde0005, 0xde3580, 0xde3805, 0xde3e80, 0xde4005,
      0xde4480, 0xde4805, 0xde4d00, 0xde4e1c, 0xde4e86, 0xde4f46, 0xde4f98,
      0xde5010, 0xde5200, 0xe78006, 0xe79700, 0xe79806, 0xe7a380, 0xe7a81c,
      0xe7e200, 0xe8001c, 0xe87b00, 0xe8801c, 0xe89380, 0xe8949c, 0xe8b288,
      0xe8b386, 0xe8b51c, 0xe8b688, 0xe8b990, 0xe8bd86, 0xe8c19c, 0xe8c286,
      0xe8c61c, 0xe8d506, 0xe8d71c, 0xe8f580, 0xe9001c, 0xe92106, 0xe9229c,
      0xe92300, 0xe9600b, 0xe96a00, 0xe9700b, 0xe97a00, 0xe9801c, 0xe9ab80,
      0xe9b00b, 0xe9bc80, 0xea0001, 0xea0d02, 0xea1a01, 0xea2702, 0xea2a80,
      0xea2b02, 0xea3401, 0xea4102, 0xea4e01, 0xea4e80, 0xea4f01, 0xea5000,
      0xea5101, 0xea5180, 0xea5281, 0xea5380, 0xea5481, 0xea5680, 0xea5701,
      0xea5b02, 0xea5d00, 0xea5d82, 0xea5e00, 0xea5e82, 0xea6200, 0xea6282,
      0xea6801, 0xea7502, 0xea8201, 0xea8300, 0xea8381, 0xea8580, 0xea8681,
      0xea8a80, 0xea8b01, 0xea8e80, 0xea8f02, 0xea9c01, 0xea9d00, 0xea9d81,
      0xea9f80, 0xeaa001, 0xeaa280, 0xeaa301, 0xeaa380, 0xeaa501, 0xeaa880,
      0xeaa902, 0xeab601, 0xeac302, 0xead001, 0xeadd02, 0xeaea01, 0xeaf702,
      0xeb0401, 0xeb1102, 0xeb1e01, 0xeb2b02, 0xeb3801, 0xeb4502, 0xeb5300,
      0xeb5401, 0xeb6099, 0xeb6102, 0xeb6d99, 0xeb6e02, 0xeb7101, 0xeb7d99,
      0xeb7e02, 0xeb8a99, 0xeb8b02, 0xeb8e01, 0xeb9a99, 0xeb9b02, 0xeba799,
      0xeba802, 0xebab01, 0xebb799, 0xebb802, 0xebc499, 0xebc502, 0xebc801,
      0xebd499, 0xebd502, 0xebe199, 0xebe202, 0xebe521, 0xebe600, 0xebe709,
      0xec001c, 0xed0006, 0xed1b9c, 0xed1d86, 0xed369c, 0xed3a86, 0xed3b1c,
      0xed4206, 0xed429c, 0xed4398, 0xed4600, 0xed4d86, 0xed5000, 0xed5086,
      0xed5800, 0xef8002, 0xef8505, 0xef8582, 0xef8f80, 0xef9282, 0xef9580,
      0xf00046, 0xf00380, 0xf00446, 0xf00c80, 0xf00dc6, 0xf01100, 0xf011c6,
      0xf01280, 0xf01346, 0xf01580, 0x10f01804, 0xf03700, 0xf047c6, 0xf04800,
      0xf08005, 0xf09680, 0xf09806, 0xf09b84, 0xf09f00, 0xf0a009, 0xf0a500,
      0xf0a705, 0xf0a79c, 0xf0a800, 0xf14805, 0xf15706, 0xf15780, 0xf16005,
      0xf17606, 0xf17809, 0xf17d00, 0xf17f9a, 0xf18000, 0xf26805, 0xf27584,
      0xf27606, 0xf27809, 0xf27d00, 0xf3f005, 0xf3f380, 0xf3f405, 0xf3f600,
      0xf3f685, 0xf3f780, 0xf3f805, 0xf3ff80, 0xf40005, 0xf46280, 0xf4638b,
      0xf46806, 0xf46b80, 0xf48001, 0xf49102, 0xf4a206, 0xf4a3c6, 0xf4a406,
      0xf4a584, 0xf4a600, 0xf4a809, 0xf4ad00, 0xf4af18, 0xf4b000, 0xf6388b,
      0xf6561c, 0xf6568b, 0xf6581a, 0xf6588b, 0xf65a80, 0xf6808b, 0xf6971c,
      0xf6978b, 0xf69f00, 0xf70005, 0xf70200, 0xf70285, 0xf71000, 0xf71085,
      0xf71180, 0xf71205, 0xf71280, 0xf71385, 0xf71400, 0xf71485, 0xf71980,
      0xf71a05, 0xf71c00, 0xf71c85, 0xf71d00, 0xf71d85, 0xf71e00, 0xf72105,
      0xf72180, 0xf72385, 0xf72400, 0xf72485, 0xf72500, 0xf72585, 0xf72600,
      0xf72685, 0xf72800, 0xf72885, 0xf72980, 0xf72a05, 0xf72a80, 0xf72b85,
      0xf72c00, 0xf72c85, 0xf72d00, 0xf72d85, 0xf72e00, 0xf72e85, 0xf72f00,
      0xf72f85, 0xf73000, 0xf73085, 0xf73180, 0xf73205, 0xf73280, 0xf73385,
      0xf73580, 0xf73605, 0xf73980, 0xf73a05, 0xf73c00, 0xf73c85, 0xf73e80,
      0xf73f05, 0xf73f80, 0xf74005, 0xf74500, 0xf74585, 0xf74e00, 0xf75085,
      0xf75200, 0xf75285, 0xf75500, 0xf75585, 0xf75e00, 0xf77819, 0xf77900,
      0xf8001c, 0xf81600, 0xf8181c, 0xf84a00, 0xf8501c, 0xf85780, 0xf8589c,
      0xf86000, 0xf8609c, 0xf86800, 0xf8689c, 0xf87b00, 0xf8800b, 0xf8869c,
      0x20f8981c, 0xf8a51c, 0x20f8a81c, 0xf8b51c, 0x20f8b81c, 0xf8c51c,
      0xf8d700, 0xf8f31c, 0xf90180, 0xf9081c, 0xf91e00, 0xf9201c, 0xf92480,
      0xf9281c, 0xf92900, 0xf9301c, 0xf93300, 0xf9801c, 0xf9fd9b, 0xfa001c,
      0xfb6c00, 0xfb6e1c, 0xfb7680, 0xfb781c, 0xfb7e80, 0xfb801c, 0xfbbb80,
      0xfbbd9c, 0xfbed00, 0xfbf01c, 0xfbf600, 0xfbf81c, 0xfbf880, 0xfc001c,
      0xfc0600, 0xfc081c, 0xfc2400, 0xfc281c, 0xfc2d00, 0xfc301c, 0xfc4400,
      0xfc481c, 0xfc5700, 0xfc581c, 0xfc5900, 0xfc801c, 0xfd2a00, 0xfd301c,
      0xfd3700, 0xfd381c, 0xfd3e80, 0xfd401c, 0xfd4480, 0xfd481c, 0xfd5f00,
      0xfd5f9c, 0xfd6300, 0xfd671c, 0xfd6e00, 0xfd701c, 0xfd7480, 0xfd781c,
      0xfd7c80, 0xfd801c, 0xfdc980, 0xfdca1c, 0xfde580, 0xfdf809, 0xfdfd00,
      0x1000005, 0x1537000, 0x1538005, 0x15b9d00, 0x15ba005, 0x15c0f00,
      0x15c1005, 0x1675100, 0x1675805, 0x175f080, 0x17c0005, 0x17d0f00,
      0x1800005, 0x189a580, 0x189a805, 0x191d800, 0x7000090, 0x7000100,
      0x7001010, 0x7004000, 0x7008006, 0x700f800, 0x7800012, 0x7ffff00,
      0x8000012, 0x87fff00
      // END GENERATED: [unicode-data-ranges]
  )

  private val scriptData: Array[Int] = Array(
      // BEGIN GENERATED: [script-data]
      0x0, 0x4101, 0x5b00, 0x6101, 0x7b00, 0xaa01, 0xab00, 0xba01, 0xbb00,
      0xc001, 0xd700, 0xd801, 0xf700, 0xf801, 0x2b900, 0x2e001, 0x2e500,
      0x2ea22, 0x2ec00, 0x30028, 0x37002, 0x37400, 0x37502, 0x378a3, 0x37a02,
      0x37e00, 0x37f02, 0x380a3, 0x38402, 0x38500, 0x38602, 0x38700, 0x38802,
      0x38ba3, 0x38c02, 0x38da3, 0x38e02, 0x3a2a3, 0x3a302, 0x3e236, 0x3f002,
      0x40003, 0x48528, 0x48703, 0x530a3, 0x53104, 0x557a3, 0x55904, 0x58ba3,
      0x58d04, 0x590a3, 0x59105, 0x5c8a3, 0x5d005, 0x5eba3, 0x5ef05, 0x5f5a3,
      0x60006, 0x60500, 0x60606, 0x60c00, 0x60d06, 0x61b00, 0x61c06, 0x61f00,
      0x62006, 0x64000, 0x64106, 0x64b28, 0x65606, 0x67028, 0x67106, 0x6dd00,
      0x6de06, 0x70007, 0x70ea3, 0x70f07, 0x74ba3, 0x74d07, 0x75006, 0x78008,
      0x7b2a3, 0x7c041, 0x7fba3, 0x7fd41, 0x80052, 0x82ea3, 0x83052, 0x83fa3,
      0x84053, 0x85ca3, 0x85e53, 0x85fa3, 0x86007, 0x86ba3, 0x87006, 0x88fa3,
      0x89006, 0x892a3, 0x89806, 0x8e200, 0x8e306, 0x90009, 0x95128, 0x95509,
      0x96400, 0x96609, 0x9800a, 0x984a3, 0x9850a, 0x98da3, 0x98f0a, 0x991a3,
      0x9930a, 0x9a9a3, 0x9aa0a, 0x9b1a3, 0x9b20a, 0x9b3a3, 0x9b60a, 0x9baa3,
      0x9bc0a, 0x9c5a3, 0x9c70a, 0x9c9a3, 0x9cb0a, 0x9cfa3, 0x9d70a, 0x9d8a3,
      0x9dc0a, 0x9dea3, 0x9df0a, 0x9e4a3, 0x9e60a, 0x9ffa3, 0xa010b, 0xa04a3,
      0xa050b, 0xa0ba3, 0xa0f0b, 0xa11a3, 0xa130b, 0xa29a3, 0xa2a0b, 0xa31a3,
      0xa320b, 0xa34a3, 0xa350b, 0xa37a3, 0xa380b, 0xa3aa3, 0xa3c0b, 0xa3da3,
      0xa3e0b, 0xa43a3, 0xa470b, 0xa49a3, 0xa4b0b, 0xa4ea3, 0xa510b, 0xa52a3,
      0xa590b, 0xa5da3, 0xa5e0b, 0xa5fa3, 0xa660b, 0xa77a3, 0xa810c, 0xa84a3,
      0xa850c, 0xa8ea3, 0xa8f0c, 0xa92a3, 0xa930c, 0xaa9a3, 0xaaa0c, 0xab1a3,
      0xab20c, 0xab4a3, 0xab50c, 0xabaa3, 0xabc0c, 0xac6a3, 0xac70c, 0xacaa3,
      0xacb0c, 0xacea3, 0xad00c, 0xad1a3, 0xae00c, 0xae4a3, 0xae60c, 0xaf2a3,
      0xaf90c, 0xb00a3, 0xb010d, 0xb04a3, 0xb050d, 0xb0da3, 0xb0f0d, 0xb11a3,
      0xb130d, 0xb29a3, 0xb2a0d, 0xb31a3, 0xb320d, 0xb34a3, 0xb350d, 0xb3aa3,
      0xb3c0d, 0xb45a3, 0xb470d, 0xb49a3, 0xb4b0d, 0xb4ea3, 0xb550d, 0xb58a3,
      0xb5c0d, 0xb5ea3, 0xb5f0d, 0xb64a3, 0xb660d, 0xb78a3, 0xb820e, 0xb84a3,
      0xb850e, 0xb8ba3, 0xb8e0e, 0xb91a3, 0xb920e, 0xb96a3, 0xb990e, 0xb9ba3,
      0xb9c0e, 0xb9da3, 0xb9e0e, 0xba0a3, 0xba30e, 0xba5a3, 0xba80e, 0xbaba3,
      0xbae0e, 0xbbaa3, 0xbbe0e, 0xbc3a3, 0xbc60e, 0xbc9a3, 0xbca0e, 0xbcea3,
      0xbd00e, 0xbd1a3, 0xbd70e, 0xbd8a3, 0xbe60e, 0xbfba3, 0xc000f, 0xc0da3,
      0xc0e0f, 0xc11a3, 0xc120f, 0xc29a3, 0xc2a0f, 0xc3aa3, 0xc3c0f, 0xc45a3,
      0xc460f, 0xc49a3, 0xc4a0f, 0xc4ea3, 0xc550f, 0xc57a3, 0xc580f, 0xc5ba3,
      0xc5d0f, 0xc5ea3, 0xc600f, 0xc64a3, 0xc660f, 0xc70a3, 0xc770f, 0xc8010,
      0xc8da3, 0xc8e10, 0xc91a3, 0xc9210, 0xca9a3, 0xcaa10, 0xcb4a3, 0xcb510,
      0xcbaa3, 0xcbc10, 0xcc5a3, 0xcc610, 0xcc9a3, 0xcca10, 0xccea3, 0xcd510,
      0xcd7a3, 0xcdd10, 0xcdfa3, 0xce010, 0xce4a3, 0xce610, 0xcf0a3, 0xcf110,
      0xcf4a3, 0xd0011, 0xd0da3, 0xd0e11, 0xd11a3, 0xd1211, 0xd45a3, 0xd4611,
      0xd49a3, 0xd4a11, 0xd50a3, 0xd5411, 0xd64a3, 0xd6611, 0xd80a3, 0xd8112,
      0xd84a3, 0xd8512, 0xd97a3, 0xd9a12, 0xdb2a3, 0xdb312, 0xdbca3, 0xdbd12,
      0xdbea3, 0xdc012, 0xdc7a3, 0xdca12, 0xdcba3, 0xdcf12, 0xdd5a3, 0xdd612,
      0xdd7a3, 0xdd812, 0xde0a3, 0xde612, 0xdf0a3, 0xdf212, 0xdf5a3, 0xe0113,
      0xe3ba3, 0xe3f00, 0xe4013, 0xe5ca3, 0xe8114, 0xe83a3, 0xe8414, 0xe85a3,
      0xe8614, 0xe8ba3, 0xe8c14, 0xea4a3, 0xea514, 0xea6a3, 0xea714, 0xebea3,
      0xec014, 0xec5a3, 0xec614, 0xec7a3, 0xec814, 0xecfa3, 0xed014, 0xedaa3,
      0xedc14, 0xee0a3, 0xf0015, 0xf48a3, 0xf4915, 0xf6da3, 0xf7115, 0xf98a3,
      0xf9915, 0xfbda3, 0xfbe15, 0xfcda3, 0xfce15, 0xfd500, 0xfd915, 0xfdba3,
      0x100016, 0x10a017, 0x10c6a3, 0x10c717, 0x10c8a3, 0x10cd17, 0x10cea3,
      0x10d017, 0x10fb00, 0x10fc17, 0x110018, 0x120019, 0x1249a3, 0x124a19,
      0x124ea3, 0x125019, 0x1257a3, 0x125819, 0x1259a3, 0x125a19, 0x125ea3,
      0x126019, 0x1289a3, 0x128a19, 0x128ea3, 0x129019, 0x12b1a3, 0x12b219,
      0x12b6a3, 0x12b819, 0x12bfa3, 0x12c019, 0x12c1a3, 0x12c219, 0x12c6a3,
      0x12c819, 0x12d7a3, 0x12d819, 0x1311a3, 0x131219, 0x1316a3, 0x131819,
      0x135ba3, 0x135d19, 0x137da3, 0x138019, 0x139aa3, 0x13a01a, 0x13f6a3,
      0x13f81a, 0x13fea3, 0x14001b, 0x16801c, 0x169da3, 0x16a01d, 0x16eb00,
      0x16ee1d, 0x16f9a3, 0x170029, 0x1716a3, 0x171f29, 0x17202a, 0x173500,
      0x1737a3, 0x17402b, 0x1754a3, 0x17602c, 0x176da3, 0x176e2c, 0x1771a3,
      0x17722c, 0x1774a3, 0x17801e, 0x17dea3, 0x17e01e, 0x17eaa3, 0x17f01e,
      0x17faa3, 0x18001f, 0x180200, 0x18041f, 0x180500, 0x18061f, 0x181aa3,
      0x18201f, 0x1879a3, 0x18801f, 0x18aba3, 0x18b01b, 0x18f6a3, 0x19002d,
      0x191fa3, 0x19202d, 0x192ca3, 0x19302d, 0x193ca3, 0x19402d, 0x1941a3,
      0x19442d, 0x19502e, 0x196ea3, 0x19702e, 0x1975a3, 0x198037, 0x19aca3,
      0x19b037, 0x19caa3, 0x19d037, 0x19dba3, 0x19de37, 0x19e01e, 0x1a0035,
      0x1a1ca3, 0x1a1e35, 0x1a204e, 0x1a5fa3, 0x1a604e, 0x1a7da3, 0x1a7f4e,
      0x1a8aa3, 0x1a904e, 0x1a9aa3, 0x1aa04e, 0x1aaea3, 0x1ab028, 0x1acfa3,
      0x1b003d, 0x1b4da3, 0x1b503d, 0x1b7fa3, 0x1b8042, 0x1bc043, 0x1bf4a3,
      0x1bfc43, 0x1c0044, 0x1c38a3, 0x1c3b44, 0x1c4aa3, 0x1c4d44, 0x1c5045,
      0x1c8003, 0x1c89a3, 0x1c9017, 0x1cbba3, 0x1cbd17, 0x1cc042, 0x1cc8a3,
      0x1cd028, 0x1cd300, 0x1cd428, 0x1ce100, 0x1ce228, 0x1ce900, 0x1ced28,
      0x1cee00, 0x1cf428, 0x1cf500, 0x1cf828, 0x1cfa00, 0x1cfba3, 0x1d0001,
      0x1d2602, 0x1d2b03, 0x1d2c01, 0x1d5d02, 0x1d6201, 0x1d6602, 0x1d6b01,
      0x1d7803, 0x1d7901, 0x1dbf02, 0x1dc028, 0x1e0001, 0x1f0002, 0x1f16a3,
      0x1f1802, 0x1f1ea3, 0x1f2002, 0x1f46a3, 0x1f4802, 0x1f4ea3, 0x1f5002,
      0x1f58a3, 0x1f5902, 0x1f5aa3, 0x1f5b02, 0x1f5ca3, 0x1f5d02, 0x1f5ea3,
      0x1f5f02, 0x1f7ea3, 0x1f8002, 0x1fb5a3, 0x1fb602, 0x1fc5a3, 0x1fc602,
      0x1fd4a3, 0x1fd602, 0x1fdca3, 0x1fdd02, 0x1ff0a3, 0x1ff202, 0x1ff5a3,
      0x1ff602, 0x1fffa3, 0x200000, 0x200c28, 0x200e00, 0x2065a3, 0x206600,
      0x207101, 0x2072a3, 0x207400, 0x207f01, 0x208000, 0x208fa3, 0x209001,
      0x209da3, 0x20a000, 0x20c1a3, 0x20d028, 0x20f1a3, 0x210000, 0x212602,
      0x212700, 0x212a01, 0x212c00, 0x213201, 0x213300, 0x214e01, 0x214f00,
      0x216001, 0x218900, 0x218ca3, 0x219000, 0x2427a3, 0x244000, 0x244ba3,
      0x246000, 0x280034, 0x290000, 0x2b74a3, 0x2b7600, 0x2b96a3, 0x2b9700,
      0x2c0038, 0x2c6001, 0x2c8036, 0x2cf4a3, 0x2cf936, 0x2d0017, 0x2d26a3,
      0x2d2717, 0x2d28a3, 0x2d2d17, 0x2d2ea3, 0x2d3039, 0x2d68a3, 0x2d6f39,
      0x2d71a3, 0x2d7f39, 0x2d8019, 0x2d97a3, 0x2da019, 0x2da7a3, 0x2da819,
      0x2dafa3, 0x2db019, 0x2db7a3, 0x2db819, 0x2dbfa3, 0x2dc019, 0x2dc7a3,
      0x2dc819, 0x2dcfa3, 0x2dd019, 0x2dd7a3, 0x2dd819, 0x2ddfa3, 0x2de003,
      0x2e0000, 0x2e5ea3, 0x2e8023, 0x2e9aa3, 0x2e9b23, 0x2ef4a3, 0x2f0023,
      0x2fd6a3, 0x2ff000, 0x2ffca3, 0x300000, 0x300523, 0x300600, 0x300723,
      0x300800, 0x302123, 0x302a28, 0x302e18, 0x303000, 0x303823, 0x303c00,
      0x3040a3, 0x304120, 0x3097a3, 0x309928, 0x309b00, 0x309d20, 0x30a000,
      0x30a121, 0x30fb00, 0x30fd21, 0x3100a3, 0x310522, 0x3130a3, 0x313118,
      0x318fa3, 0x319000, 0x31a022, 0x31c000, 0x31e4a3, 0x31f021, 0x320018,
      0x321fa3, 0x322000, 0x326018, 0x327f00, 0x32d021, 0x32ff00, 0x330021,
      0x335800, 0x340023, 0x4dc000, 0x4e0023, 0xa00024, 0xa48da3, 0xa49024,
      0xa4c7a3, 0xa4d054, 0xa50046, 0xa62ca3, 0xa64003, 0xa6a055, 0xa6f8a3,
      0xa70000, 0xa72201, 0xa78800, 0xa78b01, 0xa7cba3, 0xa7d001, 0xa7d2a3,
      0xa7d301, 0xa7d4a3, 0xa7d501, 0xa7daa3, 0xa7f201, 0xa8003a, 0xa82da3,
      0xa83000, 0xa83aa3, 0xa84040, 0xa878a3, 0xa88047, 0xa8c6a3, 0xa8ce47,
      0xa8daa3, 0xa8e009, 0xa90048, 0xa92e00, 0xa92f48, 0xa93049, 0xa954a3,
      0xa95f49, 0xa96018, 0xa97da3, 0xa98056, 0xa9cea3, 0xa9cf00, 0xa9d056,
      0xa9daa3, 0xa9de56, 0xa9e016, 0xa9ffa3, 0xaa004d, 0xaa37a3, 0xaa404d,
      0xaa4ea3, 0xaa504d, 0xaa5aa3, 0xaa5c4d, 0xaa6016, 0xaa804f, 0xaac3a3,
      0xaadb4f, 0xaae057, 0xaaf7a3, 0xab0119, 0xab07a3, 0xab0919, 0xab0fa3,
      0xab1119, 0xab17a3, 0xab2019, 0xab27a3, 0xab2819, 0xab2fa3, 0xab3001,
      0xab5b00, 0xab5c01, 0xab6502, 0xab6601, 0xab6a00, 0xab6ca3, 0xab701a,
      0xabc057, 0xabeea3, 0xabf057, 0xabfaa3, 0xac0018, 0xd7a4a3, 0xd7b018,
      0xd7c7a3, 0xd7cb18, 0xd7fca3, 0xf90023, 0xfa6ea3, 0xfa7023, 0xfadaa3,
      0xfb0001, 0xfb07a3, 0xfb1304, 0xfb18a3, 0xfb1d05, 0xfb37a3, 0xfb3805,
      0xfb3da3, 0xfb3e05, 0xfb3fa3, 0xfb4005, 0xfb42a3, 0xfb4305, 0xfb45a3,
      0xfb4605, 0xfb5006, 0xfbc3a3, 0xfbd306, 0xfd3e00, 0xfd4006, 0xfd90a3,
      0xfd9206, 0xfdc8a3, 0xfdcf06, 0xfdd0a3, 0xfdf006, 0xfe0028, 0xfe1000,
      0xfe1aa3, 0xfe2028, 0xfe2e03, 0xfe3000, 0xfe53a3, 0xfe5400, 0xfe67a3,
      0xfe6800, 0xfe6ca3, 0xfe7006, 0xfe75a3, 0xfe7606, 0xfefda3, 0xfeff00,
      0xff00a3, 0xff0100, 0xff2101, 0xff3b00, 0xff4101, 0xff5b00, 0xff6621,
      0xff7000, 0xff7121, 0xff9e00, 0xffa018, 0xffbfa3, 0xffc218, 0xffc8a3,
      0xffca18, 0xffd0a3, 0xffd218, 0xffd8a3, 0xffda18, 0xffdda3, 0xffe000,
      0xffe7a3, 0xffe800, 0xffefa3, 0xfff900, 0xfffea3, 0x100002f, 0x1000ca3,
      0x1000d2f, 0x10027a3, 0x100282f, 0x1003ba3, 0x1003c2f, 0x1003ea3,
      0x1003f2f, 0x1004ea3, 0x100502f, 0x1005ea3, 0x100802f, 0x100fba3,
      0x1010000, 0x10103a3, 0x1010700, 0x10134a3, 0x1013700, 0x1014002,
      0x1018fa3, 0x1019000, 0x1019da3, 0x101a002, 0x101a1a3, 0x101d000,
      0x101fd28, 0x101fea3, 0x102804a, 0x1029da3, 0x102a04b, 0x102d1a3,
      0x102e028, 0x102e100, 0x102fca3, 0x1030025, 0x10324a3, 0x1032d25,
      0x1033026, 0x1034ba3, 0x1035077, 0x1037ba3, 0x1038030, 0x1039ea3,
      0x1039f30, 0x103a03b, 0x103c4a3, 0x103c83b, 0x103d6a3, 0x1040027,
      0x1045031, 0x1048032, 0x1049ea3, 0x104a032, 0x104aaa3, 0x104b087,
      0x104d4a3, 0x104d887, 0x104fca3, 0x1050069, 0x10528a3, 0x1053066,
      0x10564a3, 0x1056f66, 0x105709c, 0x1057ba3, 0x1057c9c, 0x1058ba3,
      0x1058c9c, 0x10593a3, 0x105949c, 0x10596a3, 0x105979c, 0x105a2a3,
      0x105a39c, 0x105b2a3, 0x105b39c, 0x105baa3, 0x105bb9c, 0x105bda3,
      0x106006d, 0x10737a3, 0x107406d, 0x10756a3, 0x107606d, 0x10768a3,
      0x1078001, 0x10786a3, 0x1078701, 0x107b1a3, 0x107b201, 0x107bba3,
      0x1080033, 0x10806a3, 0x1080833, 0x10809a3, 0x1080a33, 0x10836a3,
      0x1083733, 0x10839a3, 0x1083c33, 0x1083da3, 0x1083f33, 0x1084058,
      0x10856a3, 0x1085758, 0x1086075, 0x1088074, 0x1089fa3, 0x108a774,
      0x108b0a3, 0x108e07f, 0x108f3a3, 0x108f47f, 0x108f6a3, 0x108fb7f,
      0x109003f, 0x1091ca3, 0x1091f3f, 0x109204c, 0x1093aa3, 0x1093f4c,
      0x10940a3, 0x109805f, 0x109a060, 0x109b8a3, 0x109bc60, 0x109d0a3,
      0x109d260, 0x10a003c, 0x10a04a3, 0x10a053c, 0x10a07a3, 0x10a0c3c,
      0x10a14a3, 0x10a153c, 0x10a18a3, 0x10a193c, 0x10a36a3, 0x10a383c,
      0x10a3ba3, 0x10a3f3c, 0x10a49a3, 0x10a503c, 0x10a59a3, 0x10a6059,
      0x10a8073, 0x10aa0a3, 0x10ac06f, 0x10ae7a3, 0x10aeb6f, 0x10af7a3,
      0x10b0050, 0x10b36a3, 0x10b3950, 0x10b405a, 0x10b56a3, 0x10b585a,
      0x10b605b, 0x10b73a3, 0x10b785b, 0x10b8078, 0x10b92a3, 0x10b9978,
      0x10b9da3, 0x10ba978, 0x10bb0a3, 0x10c005c, 0x10c49a3, 0x10c8081,
      0x10cb3a3, 0x10cc081, 0x10cf3a3, 0x10cfa81, 0x10d008d, 0x10d28a3,
      0x10d308d, 0x10d3aa3, 0x10e6006, 0x10e7fa3, 0x10e8098, 0x10eaaa3,
      0x10eab98, 0x10eaea3, 0x10eb098, 0x10eb2a3, 0x10efd06, 0x10f008e,
      0x10f28a3, 0x10f308f, 0x10f5aa3, 0x10f709d, 0x10f8aa3, 0x10fb099,
      0x10fcca3, 0x10fe094, 0x10ff7a3, 0x110005d, 0x1104ea3, 0x110525d,
      0x11076a3, 0x1107f5d, 0x110805e, 0x110c3a3, 0x110cd5e, 0x110cea3,
      0x110d061, 0x110e9a3, 0x110f061, 0x110faa3, 0x1110062, 0x11135a3,
      0x1113662, 0x11148a3, 0x111506e, 0x11177a3, 0x1118063, 0x111e0a3,
      0x111e112, 0x111f5a3, 0x112006c, 0x11212a3, 0x112136c, 0x11242a3,
      0x1128080, 0x11287a3, 0x1128880, 0x11289a3, 0x1128a80, 0x1128ea3,
      0x1128f80, 0x1129ea3, 0x1129f80, 0x112aaa3, 0x112b07a, 0x112eba3,
      0x112f07a, 0x112faa3, 0x113006a, 0x11304a3, 0x113056a, 0x1130da3,
      0x1130f6a, 0x11311a3, 0x113136a, 0x11329a3, 0x1132a6a, 0x11331a3,
      0x113326a, 0x11334a3, 0x113356a, 0x1133aa3, 0x1133b28, 0x1133c6a,
      0x11345a3, 0x113476a, 0x11349a3, 0x1134b6a, 0x1134ea3, 0x113506a,
      0x11351a3, 0x113576a, 0x11358a3, 0x1135d6a, 0x11364a3, 0x113666a,
      0x1136da3, 0x113706a, 0x11375a3, 0x1140086, 0x1145ca3, 0x1145d86,
      0x11462a3, 0x114807b, 0x114c8a3, 0x114d07b, 0x114daa3, 0x1158079,
      0x115b6a3, 0x115b879, 0x115dea3, 0x1160071, 0x11645a3, 0x1165071,
      0x1165aa3, 0x116601f, 0x1166da3, 0x1168064, 0x116baa3, 0x116c064,
      0x116caa3, 0x117007d, 0x1171ba3, 0x1171d7d, 0x1172ca3, 0x117307d,
      0x11747a3, 0x1180090, 0x1183ca3, 0x118a07c, 0x118f3a3, 0x118ff7c,
      0x119009a, 0x11907a3, 0x119099a, 0x1190aa3, 0x1190c9a, 0x11914a3,
      0x119159a, 0x11917a3, 0x119189a, 0x11936a3, 0x119379a, 0x11939a3,
      0x1193b9a, 0x11947a3, 0x119509a, 0x1195aa3, 0x119a095, 0x119a8a3,
      0x119aa95, 0x119d8a3, 0x119da95, 0x119e5a3, 0x11a008c, 0x11a48a3,
      0x11a508b, 0x11aa3a3, 0x11ab01b, 0x11ac076, 0x11af9a3, 0x11b0009,
      0x11b0aa3, 0x11c0084, 0x11c09a3, 0x11c0a84, 0x11c37a3, 0x11c3884,
      0x11c46a3, 0x11c5084, 0x11c6da3, 0x11c7085, 0x11c90a3, 0x11c9285,
      0x11ca8a3, 0x11ca985, 0x11cb7a3, 0x11d0089, 0x11d07a3, 0x11d0889,
      0x11d0aa3, 0x11d0b89, 0x11d37a3, 0x11d3a89, 0x11d3ba3, 0x11d3c89,
      0x11d3ea3, 0x11d3f89, 0x11d48a3, 0x11d5089, 0x11d5aa3, 0x11d6091,
      0x11d66a3, 0x11d6791, 0x11d69a3, 0x11d6a91, 0x11d8fa3, 0x11d9091,
      0x11d92a3, 0x11d9391, 0x11d99a3, 0x11da091, 0x11daaa3, 0x11ee092,
      0x11ef9a3, 0x11f00a1, 0x11f11a3, 0x11f12a1, 0x11f3ba3, 0x11f3ea1,
      0x11f5aa3, 0x11fb054, 0x11fb1a3, 0x11fc00e, 0x11ff2a3, 0x11fff0e,
      0x120003e, 0x1239aa3, 0x124003e, 0x1246fa3, 0x124703e, 0x12475a3,
      0x124803e, 0x12544a3, 0x12f909e, 0x12ff3a3, 0x1300051, 0x13456a3,
      0x144007e, 0x14647a3, 0x1680055, 0x16a39a3, 0x16a4072, 0x16a5fa3,
      0x16a6072, 0x16a6aa3, 0x16a6e72, 0x16a709f, 0x16abfa3, 0x16ac09f,
      0x16acaa3, 0x16ad067, 0x16aeea3, 0x16af067, 0x16af6a3, 0x16b006b,
      0x16b46a3, 0x16b506b, 0x16b5aa3, 0x16b5b6b, 0x16b62a3, 0x16b636b,
      0x16b78a3, 0x16b7d6b, 0x16b90a3, 0x16e4093, 0x16e9ba3, 0x16f0065,
      0x16f4ba3, 0x16f4f65, 0x16f88a3, 0x16f8f65, 0x16fa0a3, 0x16fe088,
      0x16fe18a, 0x16fe223, 0x16fe49b, 0x16fe5a3, 0x16ff023, 0x16ff2a3,
      0x1700088, 0x187f8a3, 0x1880088, 0x18b009b, 0x18cd6a3, 0x18d0088,
      0x18d09a3, 0x1aff021, 0x1aff4a3, 0x1aff521, 0x1affca3, 0x1affd21,
      0x1afffa3, 0x1b00021, 0x1b00120, 0x1b12021, 0x1b123a3, 0x1b13220,
      0x1b133a3, 0x1b15020, 0x1b153a3, 0x1b15521, 0x1b156a3, 0x1b16421,
      0x1b168a3, 0x1b1708a, 0x1b2fca3, 0x1bc0068, 0x1bc6ba3, 0x1bc7068,
      0x1bc7da3, 0x1bc8068, 0x1bc89a3, 0x1bc9068, 0x1bc9aa3, 0x1bc9c68,
      0x1bca000, 0x1bca4a3, 0x1cf0028, 0x1cf2ea3, 0x1cf3028, 0x1cf47a3,
      0x1cf5000, 0x1cfc4a3, 0x1d00000, 0x1d0f6a3, 0x1d10000, 0x1d127a3,
      0x1d12900, 0x1d16728, 0x1d16a00, 0x1d17b28, 0x1d18300, 0x1d18528,
      0x1d18c00, 0x1d1aa28, 0x1d1ae00, 0x1d1eba3, 0x1d20002, 0x1d246a3,
      0x1d2c000, 0x1d2d4a3, 0x1d2e000, 0x1d2f4a3, 0x1d30000, 0x1d357a3,
      0x1d36000, 0x1d379a3, 0x1d40000, 0x1d455a3, 0x1d45600, 0x1d49da3,
      0x1d49e00, 0x1d4a0a3, 0x1d4a200, 0x1d4a3a3, 0x1d4a500, 0x1d4a7a3,
      0x1d4a900, 0x1d4ada3, 0x1d4ae00, 0x1d4baa3, 0x1d4bb00, 0x1d4bca3,
      0x1d4bd00, 0x1d4c4a3, 0x1d4c500, 0x1d506a3, 0x1d50700, 0x1d50ba3,
      0x1d50d00, 0x1d515a3, 0x1d51600, 0x1d51da3, 0x1d51e00, 0x1d53aa3,
      0x1d53b00, 0x1d53fa3, 0x1d54000, 0x1d545a3, 0x1d54600, 0x1d547a3,
      0x1d54a00, 0x1d551a3, 0x1d55200, 0x1d6a6a3, 0x1d6a800, 0x1d7cca3,
      0x1d7ce00, 0x1d80082, 0x1da8ca3, 0x1da9b82, 0x1daa0a3, 0x1daa182,
      0x1dab0a3, 0x1df0001, 0x1df1fa3, 0x1df2501, 0x1df2ba3, 0x1e00038,
      0x1e007a3, 0x1e00838, 0x1e019a3, 0x1e01b38, 0x1e022a3, 0x1e02338,
      0x1e025a3, 0x1e02638, 0x1e02ba3, 0x1e03003, 0x1e06ea3, 0x1e08f03,
      0x1e090a3, 0x1e10096, 0x1e12da3, 0x1e13096, 0x1e13ea3, 0x1e14096,
      0x1e14aa3, 0x1e14e96, 0x1e150a3, 0x1e290a0, 0x1e2afa3, 0x1e2c097,
      0x1e2faa3, 0x1e2ff97, 0x1e300a3, 0x1e4d0a2, 0x1e4faa3, 0x1e7e019,
      0x1e7e7a3, 0x1e7e819, 0x1e7eca3, 0x1e7ed19, 0x1e7efa3, 0x1e7f019,
      0x1e7ffa3, 0x1e80070, 0x1e8c5a3, 0x1e8c770, 0x1e8d7a3, 0x1e90083,
      0x1e94ca3, 0x1e95083, 0x1e95aa3, 0x1e95e83, 0x1e960a3, 0x1ec7100,
      0x1ecb5a3, 0x1ed0100, 0x1ed3ea3, 0x1ee0006, 0x1ee04a3, 0x1ee0506,
      0x1ee20a3, 0x1ee2106, 0x1ee23a3, 0x1ee2406, 0x1ee25a3, 0x1ee2706,
      0x1ee28a3, 0x1ee2906, 0x1ee33a3, 0x1ee3406, 0x1ee38a3, 0x1ee3906,
      0x1ee3aa3, 0x1ee3b06, 0x1ee3ca3, 0x1ee4206, 0x1ee43a3, 0x1ee4706,
      0x1ee48a3, 0x1ee4906, 0x1ee4aa3, 0x1ee4b06, 0x1ee4ca3, 0x1ee4d06,
      0x1ee50a3, 0x1ee5106, 0x1ee53a3, 0x1ee5406, 0x1ee55a3, 0x1ee5706,
      0x1ee58a3, 0x1ee5906, 0x1ee5aa3, 0x1ee5b06, 0x1ee5ca3, 0x1ee5d06,
      0x1ee5ea3, 0x1ee5f06, 0x1ee60a3, 0x1ee6106, 0x1ee63a3, 0x1ee6406,
      0x1ee65a3, 0x1ee6706, 0x1ee6ba3, 0x1ee6c06, 0x1ee73a3, 0x1ee7406,
      0x1ee78a3, 0x1ee7906, 0x1ee7da3, 0x1ee7e06, 0x1ee7fa3, 0x1ee8006,
      0x1ee8aa3, 0x1ee8b06, 0x1ee9ca3, 0x1eea106, 0x1eea4a3, 0x1eea506,
      0x1eeaaa3, 0x1eeab06, 0x1eebca3, 0x1eef006, 0x1eef2a3, 0x1f00000,
      0x1f02ca3, 0x1f03000, 0x1f094a3, 0x1f0a000, 0x1f0afa3, 0x1f0b100,
      0x1f0c0a3, 0x1f0c100, 0x1f0d0a3, 0x1f0d100, 0x1f0f6a3, 0x1f10000,
      0x1f1aea3, 0x1f1e600, 0x1f20020, 0x1f20100, 0x1f203a3, 0x1f21000,
      0x1f23ca3, 0x1f24000, 0x1f249a3, 0x1f25000, 0x1f252a3, 0x1f26000,
      0x1f266a3, 0x1f30000, 0x1f6d8a3, 0x1f6dc00, 0x1f6eda3, 0x1f6f000,
      0x1f6fda3, 0x1f70000, 0x1f777a3, 0x1f77b00, 0x1f7daa3, 0x1f7e000,
      0x1f7eca3, 0x1f7f000, 0x1f7f1a3, 0x1f80000, 0x1f80ca3, 0x1f81000,
      0x1f848a3, 0x1f85000, 0x1f85aa3, 0x1f86000, 0x1f888a3, 0x1f89000,
      0x1f8aea3, 0x1f8b000, 0x1f8b2a3, 0x1f90000, 0x1fa54a3, 0x1fa6000,
      0x1fa6ea3, 0x1fa7000, 0x1fa7da3, 0x1fa8000, 0x1fa89a3, 0x1fa9000,
      0x1fabea3, 0x1fabf00, 0x1fac6a3, 0x1face00, 0x1fadca3, 0x1fae000,
      0x1fae9a3, 0x1faf000, 0x1faf9a3, 0x1fb0000, 0x1fb93a3, 0x1fb9400,
      0x1fbcba3, 0x1fbf000, 0x1fbfaa3, 0x2000023, 0x2a6e0a3, 0x2a70023,
      0x2b73aa3, 0x2b74023, 0x2b81ea3, 0x2b82023, 0x2cea2a3, 0x2ceb023,
      0x2ebe1a3, 0x2f80023, 0x2fa1ea3, 0x3000023, 0x3134ba3, 0x3135023,
      0x323b0a3, 0xe000100, 0xe0002a3, 0xe002000, 0xe0080a3, 0xe010028,
      0xe01f0a3
      // END GENERATED: [script-data]
  )

  @noinline
  def getScriptNames(): String = {
    // BEGIN GENERATED: [script-names]
    "COMMON,ZYYY;LATIN,LATN;GREEK,GREK;CYRILLIC,CYRL;ARMENIAN,ARMN;HEBREW,HEBR;ARABIC,ARAB;SYRIAC,SYRC;THAANA,THAA;DEVANAGARI,DEVA;BENGALI,BENG;GURMUKHI,GURU;GUJARATI,GUJR;ORIYA,ORYA;TAMIL,TAML;TELUGU,TELU;KANNADA,KNDA;MALAYALAM,MLYM;SINHALA,SINH;THAI;LAO,LAOO;TIBETAN,TIBT;MYANMAR,MYMR;GEORGIAN,GEOR;HANGUL,HANG;ETHIOPIC,ETHI;CHEROKEE,CHER;CANADIAN_ABORIGINAL,CANS;OGHAM,OGAM;RUNIC,RUNR;KHMER,KHMR;MONGOLIAN,MONG;HIRAGANA,HIRA;KATAKANA,KANA;BOPOMOFO,BOPO;HAN,HANI;YI,YIII;OLD_ITALIC,ITAL;GOTHIC,GOTH;DESERET,DSRT;INHERITED,ZINH;TAGALOG,TGLG;HANUNOO,HANO;BUHID,BUHD;TAGBANWA,TAGB;LIMBU,LIMB;TAI_LE,TALE;LINEAR_B,LINB;UGARITIC,UGAR;SHAVIAN,SHAW;OSMANYA,OSMA;CYPRIOT,CPRT;BRAILLE,BRAI;BUGINESE,BUGI;COPTIC,COPT;NEW_TAI_LUE,TALU;GLAGOLITIC,GLAG;TIFINAGH,TFNG;SYLOTI_NAGRI,SYLO;OLD_PERSIAN,XPEO;KHAROSHTHI,KHAR;BALINESE,BALI;CUNEIFORM,XSUX;PHOENICIAN,PHNX;PHAGS_PA,PHAG;NKO,NKOO;SUNDANESE,SUND;BATAK,BATK;LEPCHA,LEPC;OL_CHIKI,OLCK;VAI,VAII;SAURASHTRA,SAUR;KAYAH_LI,KALI;REJANG,RJNG;LYCIAN,LYCI;CARIAN,CARI;LYDIAN,LYDI;CHAM;TAI_THAM,LANA;TAI_VIET,TAVT;AVESTAN,AVST;EGYPTIAN_HIEROGLYPHS,EGYP;SAMARITAN,SAMR;MANDAIC,MAND;LISU;BAMUM,BAMU;JAVANESE,JAVA;MEETEI_MAYEK,MTEI;IMPERIAL_ARAMAIC,ARMI;OLD_SOUTH_ARABIAN,SARB;INSCRIPTIONAL_PARTHIAN,PRTI;INSCRIPTIONAL_PAHLAVI,PHLI;OLD_TURKIC,ORKH;BRAHMI,BRAH;KAITHI,KTHI;MEROITIC_HIEROGLYPHS,MERO;MEROITIC_CURSIVE,MERC;SORA_SOMPENG,SORA;CHAKMA,CAKM;SHARADA,SHRD;TAKRI,TAKR;MIAO,PLRD;CAUCASIAN_ALBANIAN,AGHB;BASSA_VAH,BASS;DUPLOYAN,DUPL;ELBASAN,ELBA;GRANTHA,GRAN;PAHAWH_HMONG,HMNG;KHOJKI,KHOJ;LINEAR_A,LINA;MAHAJANI,MAHJ;MANICHAEAN,MANI;MENDE_KIKAKUI,MEND;MODI;MRO,MROO;OLD_NORTH_ARABIAN,NARB;NABATAEAN,NBAT;PALMYRENE,PALM;PAU_CIN_HAU,PAUC;OLD_PERMIC,PERM;PSALTER_PAHLAVI,PHLP;SIDDHAM,SIDD;KHUDAWADI,SIND;TIRHUTA,TIRH;WARANG_CITI,WARA;AHOM;ANATOLIAN_HIEROGLYPHS,HLUW;HATRAN,HATR;MULTANI,MULT;OLD_HUNGARIAN,HUNG;SIGNWRITING,SGNW;ADLAM,ADLM;BHAIKSUKI,BHKS;MARCHEN,MARC;NEWA;OSAGE,OSGE;TANGUT,TANG;MASARAM_GONDI,GONM;NUSHU,NSHU;SOYOMBO,SOYO;ZANABAZAR_SQUARE,ZANB;HANIFI_ROHINGYA,ROHG;OLD_SOGDIAN,SOGO;SOGDIAN,SOGD;DOGRA,DOGR;GUNJALA_GONDI,GONG;MAKASAR,MAKA;MEDEFAIDRIN,MEDF;ELYMAIC,ELYM;NANDINAGARI,NAND;NYIAKENG_PUACHUE_HMONG,HMNP;WANCHO,WCHO;YEZIDI,YEZI;CHORASMIAN,CHRS;DIVES_AKURU,DIAK;KHITAN_SMALL_SCRIPT,KITS;VITHKUQI,VITH;OLD_UYGHUR,OUGR;CYPRO_MINOAN,CPMN;TANGSA,TNSA;TOTO;KAWI;NAG_MUNDARI,NAGM;UNKNOWN,ZZZZ;"
    // END GENERATED: [script-names]
  }

  private val ideographicRanges: Array[Int] = Array(
      // BEGIN GENERATED: [ideographic-ranges]
      0x3006, 0x3008, 0x3021, 0x302a, 0x3038, 0x303b, 0x3400, 0x4dc0, 0x4e00,
      0xa000, 0xf900, 0xfa6e, 0xfa70, 0xfada, 0x16fe4, 0x16fe5, 0x17000,
      0x187f8, 0x18800, 0x18cd6, 0x18d00, 0x18d09, 0x1b170, 0x1b2fc, 0x20000,
      0x2a6e0, 0x2a700, 0x2b73a, 0x2b740, 0x2b81e, 0x2b820, 0x2cea2, 0x2ceb0,
      0x2ebe1, 0x2f800, 0x2fa1e, 0x30000, 0x3134b, 0x31350, 0x323b0
      // END GENERATED: [ideographic-ranges]
  )

  private val mirroredRanges: Array[Int] = Array(
      // BEGIN GENERATED: [mirrored-ranges]
      0x0028, 0x002a, 0x003c, 0x003d, 0x003e, 0x003f, 0x005b, 0x005c, 0x005d,
      0x005e, 0x007b, 0x007c, 0x007d, 0x007e, 0x00ab, 0x00ac, 0x00bb, 0x00bc,
      0x0f3a, 0x0f3e, 0x169b, 0x169d, 0x2039, 0x203b, 0x2045, 0x2047, 0x207d,
      0x207f, 0x208d, 0x208f, 0x2140, 0x2141, 0x2201, 0x2205, 0x2208, 0x220e,
      0x2211, 0x2212, 0x2215, 0x2217, 0x221a, 0x221e, 0x221f, 0x2223, 0x2224,
      0x2225, 0x2226, 0x2227, 0x222b, 0x2234, 0x2239, 0x223a, 0x223b, 0x224d,
      0x2252, 0x2256, 0x225f, 0x2261, 0x2262, 0x2263, 0x2264, 0x226c, 0x226e,
      0x228d, 0x228f, 0x2293, 0x2298, 0x2299, 0x22a2, 0x22a4, 0x22a6, 0x22b9,
      0x22be, 0x22c0, 0x22c9, 0x22ce, 0x22d0, 0x22d2, 0x22d6, 0x22ee, 0x22f0,
      0x2300, 0x2308, 0x230c, 0x2320, 0x2322, 0x2329, 0x232b, 0x2768, 0x2776,
      0x27c0, 0x27c1, 0x27c3, 0x27c7, 0x27c8, 0x27ca, 0x27cb, 0x27ce, 0x27d3,
      0x27d7, 0x27dc, 0x27df, 0x27e2, 0x27f0, 0x2983, 0x2999, 0x299b, 0x29a1,
      0x29a2, 0x29b0, 0x29b8, 0x29b9, 0x29c0, 0x29c6, 0x29c9, 0x29ca, 0x29ce,
      0x29d3, 0x29d4, 0x29d6, 0x29d8, 0x29dd, 0x29e1, 0x29e2, 0x29e3, 0x29e6,
      0x29e8, 0x29ea, 0x29f4, 0x29fa, 0x29fc, 0x29fe, 0x2a0a, 0x2a1d, 0x2a1e,
      0x2a22, 0x2a24, 0x2a25, 0x2a26, 0x2a27, 0x2a29, 0x2a2a, 0x2a2b, 0x2a2f,
      0x2a34, 0x2a36, 0x2a3c, 0x2a3f, 0x2a57, 0x2a59, 0x2a64, 0x2a66, 0x2a6a,
      0x2a6e, 0x2a6f, 0x2a71, 0x2a73, 0x2a75, 0x2a79, 0x2aa4, 0x2aa6, 0x2aae,
      0x2aaf, 0x2ad7, 0x2adc, 0x2add, 0x2ade, 0x2adf, 0x2ae2, 0x2ae7, 0x2aec,
      0x2aef, 0x2af3, 0x2af4, 0x2af7, 0x2afc, 0x2afd, 0x2afe, 0x2bfe, 0x2bff,
      0x2e02, 0x2e06, 0x2e09, 0x2e0b, 0x2e0c, 0x2e0e, 0x2e1c, 0x2e1e, 0x2e20,
      0x2e2a, 0x2e55, 0x2e5d, 0x3008, 0x3012, 0x3014, 0x301c, 0xfe59, 0xfe5f,
      0xfe64, 0xfe66, 0xff08, 0xff0a, 0xff1c, 0xff1d, 0xff1e, 0xff1f, 0xff3b,
      0xff3c, 0xff3d, 0xff3e, 0xff5b, 0xff5c, 0xff5d, 0xff5e, 0xff5f, 0xff61,
      0xff62, 0xff64, 0x1d6db, 0x1d6dc, 0x1d715, 0x1d716, 0x1d74f, 0x1d750,
      0x1d789, 0x1d78a, 0x1d7c3, 0x1d7c4
      // END GENERATED: [mirrored-ranges]
  )

  // --- regex-specific ranges, which are only used once, so they are def's

  @inline
  private def whiteSpaceRanges: Array[Int] = Array(
      // BEGIN GENERATED: [white-space-ranges]
      0x0009, 0x000e, 0x0020, 0x0021, 0x0085, 0x0086, 0x00a0, 0x00a1, 0x1680,
      0x1681, 0x2000, 0x200b, 0x2028, 0x202a, 0x202f, 0x2030, 0x205f, 0x2060,
      0x3000, 0x3001
      // END GENERATED: [white-space-ranges]
  )

  @inline
  private def hexDigitRanges: Array[Int] = Array(
      // BEGIN GENERATED: [hex-digit-ranges]
      0x0030, 0x003a, 0x0041, 0x0047, 0x0061, 0x0067, 0x0660, 0x066a, 0x06f0,
      0x06fa, 0x07c0, 0x07ca, 0x0966, 0x0970, 0x09e6, 0x09f0, 0x0a66, 0x0a70,
      0x0ae6, 0x0af0, 0x0b66, 0x0b70, 0x0be6, 0x0bf0, 0x0c66, 0x0c70, 0x0ce6,
      0x0cf0, 0x0d66, 0x0d70, 0x0de6, 0x0df0, 0x0e50, 0x0e5a, 0x0ed0, 0x0eda,
      0x0f20, 0x0f2a, 0x1040, 0x104a, 0x1090, 0x109a, 0x17e0, 0x17ea, 0x1810,
      0x181a, 0x1946, 0x1950, 0x19d0, 0x19da, 0x1a80, 0x1a8a, 0x1a90, 0x1a9a,
      0x1b50, 0x1b5a, 0x1bb0, 0x1bba, 0x1c40, 0x1c4a, 0x1c50, 0x1c5a, 0xa620,
      0xa62a, 0xa8d0, 0xa8da, 0xa900, 0xa90a, 0xa9d0, 0xa9da, 0xa9f0, 0xa9fa,
      0xaa50, 0xaa5a, 0xabf0, 0xabfa, 0xff10, 0xff1a, 0xff21, 0xff27, 0xff41,
      0xff47, 0x104a0, 0x104aa, 0x10d30, 0x10d3a, 0x11066, 0x11070, 0x110f0,
      0x110fa, 0x11136, 0x11140, 0x111d0, 0x111da, 0x112f0, 0x112fa, 0x11450,
      0x1145a, 0x114d0, 0x114da, 0x11650, 0x1165a, 0x116c0, 0x116ca, 0x11730,
      0x1173a, 0x118e0, 0x118ea, 0x11950, 0x1195a, 0x11c50, 0x11c5a, 0x11d50,
      0x11d5a, 0x11da0, 0x11daa, 0x11f50, 0x11f5a, 0x16a60, 0x16a6a, 0x16ac0,
      0x16aca, 0x16b50, 0x16b5a, 0x1d7ce, 0x1d800, 0x1e140, 0x1e14a, 0x1e2f0,
      0x1e2fa, 0x1e4f0, 0x1e4fa, 0x1e950, 0x1e95a, 0x1fbf0, 0x1fbfa
      // END GENERATED: [hex-digit-ranges]
  )

  // Avoid scalafmt/regenerateUnicodeData disagreement on this unusually short array
  // format: off
  @inline
  private def joinControlRanges: Array[Int] = Array(
      // BEGIN GENERATED: [join-control-ranges]
      0x200c, 0x200e
      // END GENERATED: [join-control-ranges]
  )
  // format: on

  @inline
  private def noncharacterRanges: Array[Int] = Array(
      // BEGIN GENERATED: [noncharacter-ranges]
      0xfdd0, 0xfdf0, 0xfffe, 0x10000, 0x1fffe, 0x20000, 0x2fffe, 0x30000,
      0x3fffe, 0x40000, 0x4fffe, 0x50000, 0x5fffe, 0x60000, 0x6fffe, 0x70000,
      0x7fffe, 0x80000, 0x8fffe, 0x90000, 0x9fffe, 0xa0000, 0xafffe, 0xb0000,
      0xbfffe, 0xc0000, 0xcfffe, 0xd0000, 0xdfffe, 0xe0000, 0xefffe, 0xf0000,
      0xffffe, 0x100000, 0x10fffe, 0x110000
      // END GENERATED: [noncharacter-ranges]
  )

  // --- end regex-specific ranges

  private val lowerCasingEntries: Array[Int] = Array(
      // BEGIN GENERATED: [lowercase-entries]
      0xa1, 0x8000c0, 0xd7, 0x8000d8, 0xdf, 0x80000100, 0x20130, 0x131,
      0x80000132, 0x138, 0x80000139, 0x149, 0x8000014a, 0xfe1c0178, 0x80000179,
      0x17f, 0x3480181, 0x80000182, 0x3380186, 0x40187, 0x188, 0x3340189,
      0x4018b, 0x18c, 0x13c018e, 0x328018f, 0x32c0190, 0x40191, 0x192,
      0x3340193, 0x33c0194, 0x195, 0x34c0196, 0x3440197, 0x40198, 0x199,
      0x34c019c, 0x354019d, 0x19e, 0x358019f, 0x800001a0, 0x36801a6, 0x401a7,
      0x1a8, 0x36801a9, 0x1aa, 0x401ac, 0x1ad, 0x36801ae, 0x401af, 0x1b0,
      0x36401b1, 0x800001b3, 0x36c01b7, 0x401b8, 0x1b9, 0x401bc, 0x1bd,
      0x801c4, 0x401c5, 0x1c6, 0x801c7, 0x401c8, 0x1c9, 0x801ca, 0x800001cb,
      0x1dd, 0x800001de, 0x1f0, 0x801f1, 0x800001f2, 0xfe7c01f6, 0xff2001f7,
      0x800001f8, 0xfdf80220, 0x221, 0x80000222, 0x234, 0xa023a, 0x4023b,
      0x23c, 0xfd74023d, 0xe023e, 0x23f, 0x40241, 0x242, 0xfcf40243, 0x1140244,
      0x11c0245, 0x80000246, 0x250, 0x80000370, 0x374, 0x40376, 0x377,
      0x1d0037f, 0x380, 0x980386, 0x387, 0x940388, 0x38b, 0x100038c, 0x38d,
      0xfc038e, 0x390, 0x800391, 0x3a2, 0x1203a3, 0x8003a4, 0x3ac, 0x2003cf,
      0x3d0, 0x800003d8, 0x3f0, 0xff1003f4, 0x3f5, 0x403f7, 0x3f8, 0xffe403f9,
      0x403fa, 0x3fb, 0xfdf803fd, 0x1400400, 0x800410, 0x430, 0x80000460,
      0x482, 0x8000048a, 0x3c04c0, 0x800004c1, 0x4cf, 0x800004d0, 0x530,
      0xc00531, 0x557, 0x718010a0, 0x10c6, 0x718010c7, 0x10c8, 0x718010cd,
      0x10ce, 0x1613a0, 0x2013f0, 0x13f6, 0xd1001c90, 0x1cbb, 0xd1001cbd,
      0x1cc0, 0x80001e00, 0x1e96, 0x89041e9e, 0x1e9f, 0x80001ea0, 0x1f00,
      0xffe01f08, 0x1f10, 0xffe01f18, 0x1f1e, 0xffe01f28, 0x1f30, 0xffe01f38,
      0x1f40, 0xffe01f48, 0x1f4e, 0xffe01f59, 0x1f5a, 0xffe01f5b, 0x1f5c,
      0xffe01f5d, 0x1f5e, 0xffe01f5f, 0x1f60, 0xffe01f68, 0x1f70, 0xffe01f88,
      0x1f90, 0xffe01f98, 0x1fa0, 0xffe01fa8, 0x1fb0, 0xffe01fb8, 0xfed81fba,
      0xffdc1fbc, 0x1fbd, 0xfea81fc8, 0xffdc1fcc, 0x1fcd, 0xffe01fd8,
      0xfe701fda, 0x1fdc, 0xffe01fe8, 0xfe401fea, 0xffe41fec, 0x1fed,
      0xfe001ff8, 0xfe081ffa, 0xffdc1ffc, 0x1ffd, 0x8a8c2126, 0x2127, 0x1a212a,
      0x1e212b, 0x212c, 0x702132, 0x2133, 0x402160, 0x2170, 0x42183, 0x2184,
      0x6824b6, 0x24d0, 0xc02c00, 0x2c30, 0x42c60, 0x2c61, 0x222c62,
      0xc4682c63, 0x262c64, 0x2c65, 0x80002c67, 0x2a2c6d, 0x2e2c6e, 0x322c6f,
      0x362c70, 0x2c71, 0x42c72, 0x2c73, 0x42c75, 0x2c76, 0x3a2c7e, 0x80002c80,
      0x2ce4, 0x80002ceb, 0x2cef, 0x42cf2, 0x2cf3, 0x8000a640, 0xa66e,
      0x8000a680, 0xa69c, 0x8000a722, 0xa730, 0x8000a732, 0xa770, 0x8000a779,
      0x3ea77d, 0x8000a77e, 0xa788, 0x4a78b, 0xa78c, 0x42a78d, 0xa78e,
      0x8000a790, 0xa794, 0x8000a796, 0x46a7aa, 0x4aa7ab, 0x4ea7ac, 0x52a7ad,
      0x46a7ae, 0xa7af, 0x56a7b0, 0x5aa7b1, 0x5ea7b2, 0xe80a7b3, 0x8000a7b4,
      0xff40a7c4, 0x62a7c5, 0x66a7c6, 0x8000a7c7, 0xa7cb, 0x4a7d0, 0xa7d1,
      0x8000a7d6, 0xa7da, 0x4a7f5, 0xa7f6, 0x80ff21, 0xff3b, 0xa10400, 0x10428,
      0xa104b0, 0x104d4, 0x9d0570, 0x1057b, 0x9d057c, 0x1058b, 0x9d058c,
      0x10593, 0x9d0594, 0x10596, 0x1010c80, 0x10cb3, 0x8118a0, 0x118c0,
      0x816e40, 0x16e60, 0x89e900, 0x1e922
      // END GENERATED: [lowercase-entries]
  )

  private val lowerCasingInstructions: Array[Int] = Array(
      // BEGIN GENERATED: [lowercase-instructions]
      0x690001, 0x3070069, 0x15158, 0x15140, 0x3, 0x4be80, 0xfffefa08,
      0xfffefdd0, 0xfffeb048, 0xfffeb0c8, 0xfffeaf20, 0xfffeb018, 0xfffeaf08,
      0xfffeaf10, 0xfffeae08, 0xfffbafe0, 0xfffad6c0, 0xfffad5e0, 0xfffad588,
      0xfffad5a8, 0xfffad5f8, 0xfffad770, 0xfffad6b0, 0xfffad758, 0xfffad5e8,
      0xfffbae40
      // END GENERATED: [lowercase-instructions]
  )

  private val upperCasingEntries: Array[Int] = Array(
      // BEGIN GENERATED: [uppercase-entries]
      0xa1, 0xb9c00b5, 0xb6, 0x200df, 0xff8000e0, 0xf7, 0xff8000f8, 0x1e400ff,
      0x100, 0x80000101, 0xfc600131, 0x132, 0x80000133, 0x139, 0x8000013a,
      0xa0149, 0x14a, 0x8000014b, 0x179, 0x8000017a, 0xfb50017f, 0x30c0180,
      0x181, 0x80000183, 0x187, 0xfffc0188, 0x189, 0xfffc018c, 0x18d,
      0xfffc0192, 0x193, 0x1840195, 0x196, 0xfffc0199, 0x28c019a, 0x19b,
      0x208019e, 0x19f, 0x800001a1, 0x1a7, 0xfffc01a8, 0x1a9, 0xfffc01ad,
      0x1ae, 0xfffc01b0, 0x1b1, 0x800001b4, 0x1b8, 0xfffc01b9, 0x1ba,
      0xfffc01bd, 0x1be, 0xe001bf, 0x1c0, 0xfffc01c5, 0xfff801c6, 0x1c7,
      0xfffc01c8, 0xfff801c9, 0x1ca, 0xfffc01cb, 0xfff801cc, 0x1cd, 0x800001ce,
      0xfec401dd, 0x1de, 0x800001df, 0x1201f0, 0x1f1, 0xfffc01f2, 0xfff801f3,
      0x1f4, 0xfffc01f5, 0x1f6, 0x800001f9, 0x221, 0x80000223, 0x235,
      0xfffc023c, 0x23d, 0x1a023f, 0x241, 0xfffc0242, 0x243, 0x80000247,
      0x1e0250, 0x220251, 0x260252, 0xfcb80253, 0xfcc80254, 0x255, 0xfccc0256,
      0x258, 0xfcd80259, 0x25a, 0xfcd4025b, 0x2a025c, 0x25d, 0xfccc0260,
      0x2e0261, 0x262, 0xfcc40263, 0x264, 0x320265, 0x360266, 0x267,
      0xfcbc0268, 0xfcb40269, 0x36026a, 0x3a026b, 0x3e026c, 0x26d, 0xfcb4026f,
      0x270, 0x420271, 0xfcac0272, 0x273, 0xfca80275, 0x276, 0x46027d, 0x27e,
      0xfc980280, 0x281, 0x4a0282, 0xfc980283, 0x284, 0x4e0287, 0xfc980288,
      0xfeec0289, 0xfc9c028a, 0xfee4028c, 0x28d, 0xfc940292, 0x293, 0x52029d,
      0x56029e, 0x29f, 0x1500345, 0x346, 0x80000371, 0x375, 0xfffc0377, 0x378,
      0x208037b, 0x37e, 0x5a0390, 0x391, 0xff6803ac, 0xff6c03ad, 0x6203b0,
      0xff8003b1, 0xff8403c2, 0xff8003c3, 0xff0003cc, 0xff0403cd, 0x3cf,
      0xff0803d0, 0xff1c03d1, 0x3d2, 0xff4403d5, 0xff2803d6, 0xffe003d7, 0x3d8,
      0x800003d9, 0xfea803f0, 0xfec003f1, 0x1c03f2, 0xfe3003f3, 0x3f4,
      0xfe8003f5, 0x3f6, 0xfffc03f8, 0x3f9, 0xfffc03fb, 0x3fc, 0xff800430,
      0xfec00450, 0x460, 0x80000461, 0x483, 0x8000048b, 0x4c1, 0x800004c2,
      0xffc404cf, 0x4d0, 0x800004d1, 0x531, 0xff400561, 0x6a0587, 0x588,
      0x2f0010d0, 0x10fb, 0x2f0010fd, 0x1100, 0xffe013f8, 0x13fe, 0x9e481c80,
      0x9e4c1c81, 0x9e701c82, 0x9e781c83, 0x9e741c85, 0x9e901c86, 0x9f6c1c87,
      0x721c88, 0x1c89, 0x761d79, 0x1d7a, 0x3b981d7d, 0x1d7e, 0x7a1d8e, 0x1d8f,
      0x80001e01, 0x7e1e96, 0x861e97, 0x8e1e98, 0x961e99, 0x9e1e9a, 0xff141e9b,
      0x1e9c, 0x80001ea1, 0x201f00, 0x1f08, 0x201f10, 0x1f16, 0x201f20, 0x1f28,
      0x201f30, 0x1f38, 0x201f40, 0x1f46, 0xa61f50, 0x201f51, 0xae1f52,
      0x201f53, 0xb61f54, 0x201f55, 0xbe1f56, 0x201f57, 0x1f58, 0x201f60,
      0x1f68, 0x1281f70, 0x1581f72, 0x1901f76, 0x2001f78, 0x1c01f7a, 0x1f81f7c,
      0x1f7e, 0xc61f80, 0x201fb0, 0xca1fb2, 0xd21fb3, 0xda1fb4, 0x1fb5,
      0xe21fb6, 0xea1fb7, 0x1fb8, 0xd21fbc, 0x1fbd, 0x8f6c1fbe, 0x1fbf,
      0xf21fc2, 0xfa1fc3, 0x1021fc4, 0x1fc5, 0x10a1fc6, 0x1121fc7, 0x1fc8,
      0xfa1fcc, 0x1fcd, 0x201fd0, 0x11a1fd2, 0x5a1fd3, 0x1fd4, 0x1221fd6,
      0x12a1fd7, 0x1fd8, 0x201fe0, 0x1321fe2, 0x621fe3, 0x13a1fe4, 0x1c1fe5,
      0x1421fe6, 0x14a1fe7, 0x1fe8, 0x1521ff2, 0x15a1ff3, 0x1621ff4, 0x1ff5,
      0x16a1ff6, 0x1721ff7, 0x1ff8, 0x15a1ffc, 0x1ffd, 0xff90214e, 0x214f,
      0xffc02170, 0x2180, 0xfffc2184, 0x2185, 0xff9824d0, 0x24ea, 0xff402c30,
      0x2c60, 0xfffc2c61, 0x2c62, 0x17a2c65, 0x17e2c66, 0x2c67, 0x80002c68,
      0x2c6e, 0xfffc2c73, 0x2c74, 0xfffc2c76, 0x2c77, 0x80002c81, 0x2ce5,
      0x80002cec, 0x2cf0, 0xfffc2cf3, 0x2cf4, 0x8e802d00, 0x2d26, 0x8e802d27,
      0x2d28, 0x8e802d2d, 0x2d2e, 0x8000a641, 0xa66f, 0x8000a681, 0xa69d,
      0x8000a723, 0xa731, 0x8000a733, 0xa771, 0x8000a77a, 0xa77e, 0x8000a77f,
      0xa789, 0xfffca78c, 0xa78d, 0x8000a791, 0xc0a794, 0xa795, 0x8000a797,
      0xa7ab, 0x8000a7b5, 0xa7c5, 0x8000a7c8, 0xa7cc, 0xfffca7d1, 0xa7d2,
      0x8000a7d7, 0xa7db, 0xfffca7f6, 0xa7f7, 0xf180ab53, 0xab54, 0x182ab70,
      0xabc0, 0x186fb00, 0x18efb01, 0x196fb02, 0x19efb03, 0x1a6fb04, 0x1aefb05,
      0x1b6fb06, 0xfb07, 0x1befb13, 0x1c6fb14, 0x1cefb15, 0x1d6fb16, 0x1defb17,
      0xfb18, 0xff80ff41, 0xff5b, 0xff610428, 0x10450, 0xff6104d8, 0x104fc,
      0xff650597, 0x105a2, 0xff6505a3, 0x105b2, 0xff6505b3, 0x105ba,
      0xff6505bb, 0x105bd, 0xff010cc0, 0x10cf3, 0xff8118c0, 0x118e0,
      0xff816e60, 0x16e80, 0xff79e922, 0x1e944
      // END GENERATED: [uppercase-entries]
  )

  private val upperCasingInstructions: Array[Int] = Array(
      // BEGIN GENERATED: [uppercase-instructions]
      0xdf0001, 0x530053, 0x1490001, 0x4e02bc, 0x1f00001, 0x30c004a, 0x151f8,
      0x150f8, 0x150e0, 0x150f0, 0x52a78, 0x52a58, 0x52940, 0x52a20, 0x14fb8,
      0x52a08, 0x14fe8, 0x14f38, 0x52a18, 0x52950, 0x528a8, 0x52890, 0x3990002,
      0x3010308, 0x3a50002, 0x3010308, 0x5870001, 0x5520535, 0x44e10, 0x45020,
      0x451c0, 0x1e960001, 0x3310048, 0x1e970001, 0x3080054, 0x1e980001,
      0x30a0057, 0x1e990001, 0x30a0059, 0x1e9a0001, 0x2be0041, 0x1f500001,
      0x31303a5, 0x3a50002, 0x3000313, 0x3a50002, 0x3010313, 0x3a50002,
      0x3420313, 0x4, 0x1fb20001, 0x3991fba, 0x1fbc0001, 0x3990391, 0x1fb40001,
      0x3990386, 0x1fb60001, 0x3420391, 0x3910002, 0x3990342, 0x1fc20001,
      0x3991fca, 0x1fcc0001, 0x3990397, 0x1fc40001, 0x3990389, 0x1fc60001,
      0x3420397, 0x3970002, 0x3990342, 0x3990002, 0x3000308, 0x1fd60001,
      0x3420399, 0x3990002, 0x3420308, 0x3a50002, 0x3000308, 0x1fe40001,
      0x31303a1, 0x1fe60001, 0x34203a5, 0x3a50002, 0x3420308, 0x1ff20001,
      0x3991ffa, 0x1ffc0001, 0x39903a9, 0x1ff40001, 0x399038f, 0x1ff60001,
      0x34203a9, 0x3a90002, 0x3990342, 0xfffeaea8, 0xfffeaec0, 0xfffb4180,
      0xfb000001, 0x460046, 0xfb010001, 0x490046, 0xfb020001, 0x4c0046,
      0x460002, 0x490046, 0x460002, 0x4c0046, 0xfb050001, 0x540053, 0xfb060001,
      0x540053, 0xfb130001, 0x5460544, 0xfb140001, 0x5350544, 0xfb150001,
      0x53b0544, 0xfb160001, 0x546054e, 0xfb170001, 0x53d0544
      // END GENERATED: [uppercase-instructions]
  )

  private val caseFoldingEntries: Array[Int] = Array(
      // BEGIN GENERATED: [casefolding-entries]
      0xa1, 0xc1c00b5, 0xb6, 0x8000c0, 0xd7, 0x8000d8, 0xdf, 0x80000100,
      0xfce40130, 0xfce00131, 0x80000132, 0x138, 0x80000139, 0x149, 0x8000014a,
      0xfe1c0178, 0x80000179, 0xfbd0017f, 0x180, 0x3480181, 0x80000182,
      0x3380186, 0x40187, 0x188, 0x3340189, 0x4018b, 0x18c, 0x13c018e,
      0x328018f, 0x32c0190, 0x40191, 0x192, 0x3340193, 0x33c0194, 0x195,
      0x34c0196, 0x3440197, 0x40198, 0x199, 0x34c019c, 0x354019d, 0x19e,
      0x358019f, 0x800001a0, 0x36801a6, 0x401a7, 0x1a8, 0x36801a9, 0x1aa,
      0x401ac, 0x1ad, 0x36801ae, 0x401af, 0x1b0, 0x36401b1, 0x800001b3,
      0x36c01b7, 0x401b8, 0x1b9, 0x401bc, 0x1bd, 0x801c4, 0x401c5, 0x1c6,
      0x801c7, 0x401c8, 0x1c9, 0x801ca, 0x800001cb, 0x1dd, 0x800001de, 0x1f0,
      0x801f1, 0x800001f2, 0xfe7c01f6, 0xff2001f7, 0x800001f8, 0xfdf80220,
      0x221, 0x80000222, 0x234, 0x2023a, 0x4023b, 0x23c, 0xfd74023d, 0x6023e,
      0x23f, 0x40241, 0x242, 0xfcf40243, 0x1140244, 0x11c0245, 0x80000246,
      0x250, 0x1d00345, 0x346, 0x80000370, 0x374, 0x40376, 0x377, 0x1d0037f,
      0x380, 0x980386, 0x387, 0x940388, 0x38b, 0x100038c, 0x38d, 0xfc038e,
      0x390, 0x800391, 0x3a2, 0x8003a3, 0x3ac, 0x403c2, 0x3c3, 0x2003cf,
      0xff8803d0, 0xff9c03d1, 0x3d2, 0xffc403d5, 0xffa803d6, 0x3d7, 0x800003d8,
      0xff2803f0, 0xff4003f1, 0x3f2, 0xff1003f4, 0xff0003f5, 0x3f6, 0x403f7,
      0x3f8, 0xffe403f9, 0x403fa, 0x3fb, 0xfdf803fd, 0x1400400, 0x800410,
      0x430, 0x80000460, 0x482, 0x8000048a, 0x3c04c0, 0x800004c1, 0x4cf,
      0x800004d0, 0x530, 0xc00531, 0x557, 0x718010a0, 0x10c6, 0x718010c7,
      0x10c8, 0x718010cd, 0x10ce, 0xa13a0, 0x2013f0, 0x13f6, 0x9ec81c80,
      0x9ecc1c81, 0x9ef01c82, 0x9ef81c83, 0x9ef41c85, 0x9f101c86, 0x9f701c87,
      0xe1c88, 0x1c89, 0xd1001c90, 0x1cbb, 0xd1001cbd, 0x1cc0, 0x80001e00,
      0x1e96, 0xff181e9b, 0x1e9c, 0x89041e9e, 0x1e9f, 0x80001ea0, 0x1f00,
      0xffe01f08, 0x1f10, 0xffe01f18, 0x1f1e, 0xffe01f28, 0x1f30, 0xffe01f38,
      0x1f40, 0xffe01f48, 0x1f4e, 0xffe01f59, 0x1f5a, 0xffe01f5b, 0x1f5c,
      0xffe01f5d, 0x1f5e, 0xffe01f5f, 0x1f60, 0xffe01f68, 0x1f70, 0xffe01f88,
      0x1f90, 0xffe01f98, 0x1fa0, 0xffe01fa8, 0x1fb0, 0xffe01fb8, 0xfed81fba,
      0xffdc1fbc, 0x1fbd, 0x8fec1fbe, 0x1fbf, 0xfea81fc8, 0xffdc1fcc, 0x1fcd,
      0xffe01fd8, 0xfe701fda, 0x1fdc, 0xffe01fe8, 0xfe401fea, 0xffe41fec,
      0x1fed, 0xfe001ff8, 0xfe081ffa, 0xffdc1ffc, 0x1ffd, 0x8a8c2126, 0x2127,
      0x12212a, 0x16212b, 0x212c, 0x702132, 0x2133, 0x402160, 0x2170, 0x42183,
      0x2184, 0x6824b6, 0x24d0, 0xc02c00, 0x2c30, 0x42c60, 0x2c61, 0x1a2c62,
      0xc4682c63, 0x1e2c64, 0x2c65, 0x80002c67, 0x222c6d, 0x262c6e, 0x2a2c6f,
      0x2e2c70, 0x2c71, 0x42c72, 0x2c73, 0x42c75, 0x2c76, 0x322c7e, 0x80002c80,
      0x2ce4, 0x80002ceb, 0x2cef, 0x42cf2, 0x2cf3, 0x8000a640, 0xa66e,
      0x8000a680, 0xa69c, 0x8000a722, 0xa730, 0x8000a732, 0xa770, 0x8000a779,
      0x36a77d, 0x8000a77e, 0xa788, 0x4a78b, 0xa78c, 0x3aa78d, 0xa78e,
      0x8000a790, 0xa794, 0x8000a796, 0x3ea7aa, 0x42a7ab, 0x46a7ac, 0x4aa7ad,
      0x3ea7ae, 0xa7af, 0x4ea7b0, 0x52a7b1, 0x56a7b2, 0xe80a7b3, 0x8000a7b4,
      0xff40a7c4, 0x5aa7c5, 0x5ea7c6, 0x8000a7c7, 0xa7cb, 0x4a7d0, 0xa7d1,
      0x8000a7d6, 0xa7da, 0x4a7f5, 0xa7f6, 0x80ff21, 0xff3b, 0xa10400, 0x10428,
      0xa104b0, 0x104d4, 0x9d0570, 0x1057b, 0x9d057c, 0x1058b, 0x9d058c,
      0x10593, 0x9d0594, 0x10596, 0x1010c80, 0x10cb3, 0x8118a0, 0x118c0,
      0x816e40, 0x16e60, 0x89e900, 0x1e922
      // END GENERATED: [casefolding-entries]
  )

  private val caseFoldingInstructions: Array[Int] = Array(
      // BEGIN GENERATED: [casefolding-instructions]
      0x15158, 0x15140, 0x4be80, 0x44e18, 0xfffefa08, 0xfffefdd0, 0xfffeb048,
      0xfffeb0c8, 0xfffeaf20, 0xfffeb018, 0xfffeaf08, 0xfffeaf10, 0xfffeae08,
      0xfffbafe0, 0xfffad6c0, 0xfffad5e0, 0xfffad588, 0xfffad5a8, 0xfffad5f8,
      0xfffad770, 0xfffad6b0, 0xfffad758, 0xfffad5e8, 0xfffbae40
      // END GENERATED: [casefolding-instructions]
  )

  private val caseFoldingLoopEntries: Array[Int] = Array(
      // BEGIN GENERATED: [casefolding-loop-entries]
      0x0, 0x800041, 0x5b, 0xff800061, 0x31c0069, 0xff80006a, 0x2006b,
      0xff80006c, 0x4300073, 0xff800074, 0x7b, 0xb9c00b5, 0xb6, 0x8000c0, 0xd7,
      0x8000d8, 0x76fc00df, 0xff8000e0, 0x600e5, 0xff8000e6, 0xf7, 0xff8000f8,
      0x1e400ff, 0x80000100, 0x40130, 0xfc600131, 0x80000132, 0x138,
      0x80000139, 0x149, 0x8000014a, 0xfe1c0178, 0x80000179, 0xfb50017f,
      0x30c0180, 0x3480181, 0x80000182, 0x3380186, 0x80000187, 0x3340189,
      0x8000018b, 0x18d, 0x13c018e, 0x328018f, 0x32c0190, 0x80000191,
      0x3340193, 0x33c0194, 0x1840195, 0x34c0196, 0x3440197, 0x80000198,
      0x28c019a, 0x19b, 0x34c019c, 0x354019d, 0x208019e, 0x358019f, 0x800001a0,
      0x36801a6, 0x800001a7, 0x36801a9, 0x1aa, 0x800001ac, 0x36801ae,
      0x800001af, 0x36401b1, 0x800001b3, 0x36c01b7, 0x800001b8, 0x1ba,
      0x800001bc, 0x1be, 0xe001bf, 0x1c0, 0x401c4, 0xfff801c6, 0x401c7,
      0xfff801c9, 0x401ca, 0xfff801cc, 0x800001cd, 0xfec401dd, 0x800001de,
      0x1f0, 0x401f1, 0xfff801f3, 0x800001f4, 0xfe7c01f6, 0xff2001f7,
      0x800001f8, 0xfdf80220, 0x221, 0x80000222, 0x234, 0xa023a, 0x8000023b,
      0xfd74023d, 0xe023e, 0x12023f, 0x80000241, 0xfcf40243, 0x1140244,
      0x11c0245, 0x80000246, 0x160250, 0x1a0251, 0x1e0252, 0xfcb80253,
      0xfcc80254, 0x255, 0xfccc0256, 0x258, 0xfcd80259, 0x25a, 0xfcd4025b,
      0x22025c, 0x25d, 0xfccc0260, 0x260261, 0x262, 0xfcc40263, 0x264,
      0x2a0265, 0x2e0266, 0x267, 0xfcbc0268, 0xfcb40269, 0x2e026a, 0x32026b,
      0x36026c, 0x26d, 0xfcb4026f, 0x270, 0x3a0271, 0xfcac0272, 0x273,
      0xfca80275, 0x276, 0x3e027d, 0x27e, 0xfc980280, 0x281, 0x420282,
      0xfc980283, 0x284, 0x460287, 0xfc980288, 0xfeec0289, 0xfc9c028a,
      0xfee4028c, 0x28d, 0xfc940292, 0x293, 0x4a029d, 0x4e029e, 0x29f,
      0x1500345, 0x346, 0x80000370, 0x374, 0x80000376, 0x378, 0x208037b, 0x37e,
      0x1d0037f, 0x380, 0x980386, 0x387, 0x940388, 0x38b, 0x100038c, 0x38d,
      0xfc038e, 0x390, 0x800391, 0x3a2, 0x7c03a3, 0x8003a4, 0xff6803ac,
      0xff6c03ad, 0x3b0, 0xff8003b1, 0x7803b2, 0xff8003b3, 0x10003b5,
      0xff8003b6, 0x6403b8, 0x701403b9, 0xd803ba, 0xff8003bb, 0xf3e403bc,
      0xff8003bd, 0x5803c0, 0xc003c1, 0x403c2, 0xff8003c3, 0x3c03c6,
      0xff8003c7, 0x757403c9, 0xff8003ca, 0xff0003cc, 0xff0403cd, 0x2003cf,
      0xff0803d0, 0x8c03d1, 0x3d2, 0xff4403d5, 0xff2803d6, 0xffe003d7,
      0x800003d8, 0xfea803f0, 0xfec003f1, 0x1c03f2, 0xfe3003f3, 0xfe9003f4,
      0xfe8003f5, 0x3f6, 0x800003f7, 0xffe403f9, 0x800003fa, 0x3fc, 0xfdf803fd,
      0x1400400, 0x800410, 0xff800430, 0x61380432, 0xff800433, 0x61340434,
      0xff800435, 0x6110043e, 0xff80043f, 0x61080441, 0xff800443, 0x60f0044a,
      0xff80044b, 0xfec00450, 0x80000460, 0x40462, 0x60900463, 0x80000464,
      0x482, 0x8000048a, 0x3c04c0, 0x800004c1, 0xffc404cf, 0x800004d0, 0x530,
      0xc00531, 0x557, 0xff400561, 0x587, 0x718010a0, 0x10c6, 0x718010c7,
      0x10c8, 0x718010cd, 0x10ce, 0x2f0010d0, 0x10fb, 0x2f0010fd, 0x1100,
      0x5213a0, 0x2013f0, 0x13f6, 0xffe013f8, 0x13fe, 0x9e481c80, 0x9e4c1c81,
      0x9e701c82, 0x9e781c83, 0x41c84, 0x9e741c85, 0x9e901c86, 0x9f6c1c87,
      0x561c88, 0x1c89, 0xd1001c90, 0x1cbb, 0xd1001cbd, 0x1cc0, 0x5a1d79,
      0x1d7a, 0x3b981d7d, 0x1d7e, 0x5e1d8e, 0x1d8f, 0x80001e00, 0x41e60,
      0xe81e61, 0x80001e62, 0x1e96, 0xff141e9b, 0x1e9c, 0x89041e9e, 0x1e9f,
      0x80001ea0, 0x201f00, 0xffe01f08, 0x201f10, 0x1f16, 0xffe01f18, 0x1f1e,
      0x201f20, 0xffe01f28, 0x201f30, 0xffe01f38, 0x201f40, 0x1f46, 0xffe01f48,
      0x1f4e, 0x201f51, 0x1f52, 0x201f53, 0x1f54, 0x201f55, 0x1f56, 0x201f57,
      0x1f58, 0xffe01f59, 0x1f5a, 0xffe01f5b, 0x1f5c, 0xffe01f5d, 0x1f5e,
      0xffe01f5f, 0x201f60, 0xffe01f68, 0x1281f70, 0x1581f72, 0x1901f76,
      0x2001f78, 0x1c01f7a, 0x1f81f7c, 0x1f7e, 0x201f80, 0xffe01f88, 0x201f90,
      0xffe01f98, 0x201fa0, 0xffe01fa8, 0x201fb0, 0x1fb2, 0x241fb3, 0x1fb4,
      0xffe01fb8, 0xfed81fba, 0xffdc1fbc, 0x1fbd, 0x8e1c1fbe, 0x1fbf, 0x241fc3,
      0x1fc4, 0xfea81fc8, 0xffdc1fcc, 0x1fcd, 0x201fd0, 0x1fd2, 0xffe01fd8,
      0xfe701fda, 0x1fdc, 0x201fe0, 0x1fe2, 0x1c1fe5, 0x1fe6, 0xffe01fe8,
      0xfe401fea, 0xffe41fec, 0x1fed, 0x241ff3, 0x1ff4, 0xfe001ff8, 0xfe081ffa,
      0xffdc1ffc, 0x1ffd, 0x8a0c2126, 0x2127, 0x62212a, 0x66212b, 0x212c,
      0x702132, 0x2133, 0xff90214e, 0x214f, 0x402160, 0xffc02170, 0x2180,
      0x80002183, 0x2185, 0x6824b6, 0xff9824d0, 0x24ea, 0xc02c00, 0xff402c30,
      0x80002c60, 0x6a2c62, 0xc4682c63, 0x6e2c64, 0x722c65, 0x762c66,
      0x80002c67, 0x7a2c6d, 0x7e2c6e, 0x822c6f, 0x862c70, 0x2c71, 0x80002c72,
      0x2c74, 0x80002c75, 0x2c77, 0x8a2c7e, 0x80002c80, 0x2ce4, 0x80002ceb,
      0x2cef, 0x80002cf2, 0x2cf4, 0x8e802d00, 0x2d26, 0x8e802d27, 0x2d28,
      0x8e802d2d, 0x2d2e, 0x8000a640, 0x4a64a, 0x8ea64b, 0x8000a64c, 0xa66e,
      0x8000a680, 0xa69c, 0x8000a722, 0xa730, 0x8000a732, 0xa770, 0x8000a779,
      0x92a77d, 0x8000a77e, 0xa788, 0x8000a78b, 0x96a78d, 0xa78e, 0x8000a790,
      0xc0a794, 0xa795, 0x8000a796, 0x9aa7aa, 0x9ea7ab, 0xa2a7ac, 0xa6a7ad,
      0x9aa7ae, 0xa7af, 0xaaa7b0, 0xaea7b1, 0xb2a7b2, 0xe80a7b3, 0x8000a7b4,
      0xff40a7c4, 0xb6a7c5, 0xbaa7c6, 0x8000a7c7, 0xa7cb, 0x8000a7d0, 0xa7d2,
      0x8000a7d6, 0xa7da, 0x8000a7f5, 0xa7f7, 0xf180ab53, 0xab54, 0xbeab70,
      0xabc0, 0x80ff21, 0xff3b, 0xff80ff41, 0xff5b, 0xa10400, 0xff610428,
      0x10450, 0xa104b0, 0x104d4, 0xff6104d8, 0x104fc, 0x9d0570, 0x1057b,
      0x9d057c, 0x1058b, 0x9d058c, 0x10593, 0x9d0594, 0x10596, 0xff650597,
      0x105a2, 0xff6505a3, 0x105b2, 0xff6505b3, 0x105ba, 0xff6505bb, 0x105bd,
      0x1010c80, 0x10cb3, 0xff010cc0, 0x10cf3, 0x8118a0, 0xff8118c0, 0x118e0,
      0x816e40, 0xff816e60, 0x16e80, 0x89e900, 0xff79e922, 0x1e944
      // END GENERATED: [casefolding-loop-entries]
  )

  private val caseFoldingLoopInstructions: Array[Int] = Array(
      // BEGIN GENERATED: [casefolding-loop-instructions]
      0x105f8, 0x10230, 0x15158, 0x15140, 0x151f8, 0x150f8, 0x150e0, 0x150f0,
      0x52a78, 0x52a58, 0x52940, 0x52a20, 0x14fb8, 0x52a08, 0x14fe8, 0x14f38,
      0x52a18, 0x52950, 0x528a8, 0x52890, 0x4be80, 0x44e10, 0x45020, 0x451c0,
      0xfffef908, 0xfffefcd0, 0xfffeb048, 0xfffeb0c8, 0xfffeaea8, 0xfffeaec0,
      0xfffeaf20, 0xfffeb018, 0xfffeaf08, 0xfffeaf10, 0xfffeae08, 0xfffbb1e8,
      0xfffbafe0, 0xfffad6c0, 0xfffad5e0, 0xfffad588, 0xfffad5a8, 0xfffad5f8,
      0xfffad770, 0xfffad6b0, 0xfffad758, 0xfffad5e8, 0xfffbae40, 0xfffb4180
      // END GENERATED: [casefolding-loop-instructions]
  )

  private val caseIgnorableExtra: Array[Int] = Array(
      // BEGIN GENERATED: [case-ignorable-extra]
      0x0027, 0x002e, 0x003a, 0x00b7, 0x0387, 0x055f, 0x05f4, 0x2018, 0x2019,
      0x2024, 0x2027, 0xfe13, 0xfe52, 0xfe55, 0xff07, 0xff0e, 0xff1a
      // END GENERATED: [case-ignorable-extra]
  )
}
