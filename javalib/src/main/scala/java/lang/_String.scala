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

import scala.annotation.{switch, tailrec}

import scala.scalajs.js
import scala.scalajs.js.JSStringOps.enableJSStringOps
import scala.scalajs.LinkingInfo
import scala.scalajs.LinkingInfo.{ESVersion, esVersion, linkTimeIf, moduleKind}
import scala.scalajs.LinkingInfo.ModuleKind.WasmModule

import java.lang.constant.{Constable, ConstantDesc}
import java.nio.ByteBuffer
import java.nio.charset.Charset
import java.util.{Comparator, Locale}
import java.util.Objects.requireNonNull
import java.util.ScalaOps._
import java.util.function._
import java.util.regex._

/* This is the implementation of java.lang.String, which is a hijacked class.
 * Its instances are primitive strings. Constructors are not emitted.
 *
 * It should be declared as `class String`, but scalac really does not like
 * being forced to compile java.lang.String, so we call it `_String` instead.
 * The Scala.js compiler back-end applies some magic to rename it into `String`
 * when emitting the IR.
 */
final class _String private () // scalastyle:ignore
    extends AnyRef with java.io.Serializable with Comparable[String] with CharSequence
    with Constable with ConstantDesc {

  import _String._

  @inline
  private def thisString: String =
    this.asInstanceOf[String]

  @inline
  def length(): Int =
    throw new Error("stub") // body replaced by the compiler back-end

  @inline
  def charAt(index: Int): Char =
    throw new Error("stub") // body replaced by the compiler back-end

  // Wasm-with-JS intrinsic
  def codePointAt(index: Int): Int = {
    LinkingInfo.linkTimeIf(moduleKind != WasmModule && esVersion >= ESVersion.ES2015) {
      charAt(index) // bounds check
      this.asInstanceOf[js.Dynamic].codePointAt(index).asInstanceOf[Int]
    } {
      Character.codePointAtImpl(this, index)
    }
  }

  @noinline
  def codePointBefore(index: Int): Int =
    Character.codePointBeforeImpl(this, index)

  @noinline
  def codePointCount(beginIndex: Int, endIndex: Int): Int = {
    val count = BoundsChecks.checkStartEnd(beginIndex, endIndex, length())
    Character.codePointCountInternal(this, beginIndex, count, endIndex)
  }

  @noinline
  def offsetByCodePoints(index: Int, codePointOffset: Int): Int =
    Character.offsetByCodePointsImpl(this, index, codePointOffset)

  override def hashCode(): Int = {
    /* Spec:
     * > s[0]*31^(n-1) + s[1]*31^(n-2) + ... + s[n-1]
     *
     * which we can rewrite more formally as
     *   Σ {for k=0 to n-1} s[k]*31^(n-1-k)
     */
    val n = length()
    var h = 0
    var i = 0
    /* Invariant: h = Σ {for k=0 to i-1} s[k]*31^(i-1-k)
     * Holds at the start because the sum is empty and h = 0.
     */
    while (i != n) {
      // h = Σ {for k=0 to i-1} s[k]*31^(i-1-k)
      h = ((h << 5) - h) + charAt(i)
      i += 1
      /* i' = i + 1 hence i = i' - 1
       * and
       * h' = ((h << 5) - h) + s[i]
       *    = (h * 32 - h) + s[i]
       *    = h * 31 + s[i]
       *    = (Σ {for k=0 to i-1} s[k]*31^(i-1-k)) * 31  + s[i]
       *    = (Σ {for k=0 to i-1} s[k]*31^(i-1-k)  * 31) + s[i]
       *    = (Σ {for k=0 to i-1} s[k]*31^(i - k)      ) + s[i]
       *    = (Σ {for k=0 to i-1} s[k]*31^(i - k)      ) + s[i]*31^(i-i)
       *    = (Σ {for k=0 to i  } s[k]*31^(i - k)      )
       *    = Σ {for k=0 to i'-1} s[k]*31^(i'-1 - k)
       * which is the invariant.
       */
    }
    // Since i = n, h = Σ {for k=0 to n-1} s[k]*31^(n-1-k), as desired
    h
  }

  @inline
  override def equals(that: Any): scala.Boolean =
    this eq that.asInstanceOf[AnyRef]

  def compareTo(anotherString: String): Int = {
    // scalastyle:off return
    val thisLength = this.length()
    val strLength = anotherString.length()
    val minLength = Math.min(thisLength, strLength)

    var i = 0
    while (i != minLength) {
      val cmp = this.charAt(i) - anotherString.charAt(i)
      if (cmp != 0)
        return cmp
      i += 1
    }
    thisLength - strLength
    // scalastyle:on return
  }

  def compareToIgnoreCase(str: String): Int = {
    // scalastyle:off return
    val thisLength = this.length()
    val strLength = str.length()
    val minLength = Math.min(thisLength, strLength)

    var i = 0
    while (i != minLength) {
      val thisCP = this.codePointAt(i)
      val cmp = caseFold(thisCP) - caseFold(str.codePointAt(i))
      if (cmp != 0)
        return cmp
      i += Character.charCount(thisCP)
    }
    thisLength - strLength
    // scalastyle:on return
  }

  // Like compareToIgnoreCase when we know both strings are ASCII-only
  private[java] def asciiCompareToIgnoreCase(str: String): Int = {
    // scalastyle:off return
    @inline def asciiCaseFold(c: Char): Int =
      if (c >= 'A' && c <= 'Z') c.toInt - 'A' + 'a'
      else c.toInt

    val thisLength = this.length()
    val strLength = str.length()
    val minLength = Math.min(thisLength, strLength)

    var i = 0
    while (i != minLength) {
      val cmp = asciiCaseFold(this.charAt(i)) - asciiCaseFold(str.charAt(i))
      if (cmp != 0)
        return cmp
      i += 1
    }
    thisLength - strLength
    // scalastyle:on return
  }

  @inline
  def equalsIgnoreCase(anotherString: String): scala.Boolean = {
    // scalastyle:off return
    val len = length()
    if (anotherString == null || anotherString.length() != len) {
      false
    } else {
      var i = 0
      while (i != len) {
        val thisCP = this.codePointAt(i)
        if (caseFold(thisCP) != caseFold(anotherString.codePointAt(i)))
          return false
        i += Character.charCount(thisCP)
      }
      true
    }
    // scalastyle:on return
  }

  /** Performs case folding of a single code point for use by
   *  `equalsIgnoreCase`, `compareToIgnoreCase` and `regionMatchesIgnoreCase`.
   *
   *  This implementation respects the specification of those two methods,
   *  although that behavior does not generally conform to Unicode Case
   *  Folding.
   *
   *  Note that `charCount(caseFold(cp)) == charCount(cp)` for all code points.
   *  In other words, `caseFold(cp)` is a supplementary code point iff `cp` is
   *  a supplementary code point. This means that length- and index-related
   *  operations in the `xIgnoreCase` methods are meaningful.
   */
  @inline private def caseFold(cp: Int): Int =
    Character.toLowerCase(Character.toUpperCase(cp))

  @inline
  def concat(s: String): String =
    thisString + s

  @inline
  def contains(s: CharSequence): scala.Boolean =
    indexOf(s.toString) != -1

  @inline
  def endsWith(suffix: String): scala.Boolean = {
    LinkingInfo.linkTimeIf(moduleKind == WasmModule) {
      val thisLen = this.length()
      val suffixLen = suffix.length()
      suffixLen <= thisLen && substringExistsAt(suffix, thisLen - suffixLen)
    } {
      if (LinkingInfo.esVersion >= ESVersion.ES2015) {
        thisString.asInstanceOf[js.Dynamic]
          .endsWith(requireNonNull(suffix))
          .asInstanceOf[scala.Boolean]
      } else {
        thisString.jsSubstring(this.length() - suffix.length()) == suffix
      }
    }
  }

  def getBytes(): Array[scala.Byte] =
    getBytes(Charset.defaultCharset())

  def getBytes(charsetName: String): Array[scala.Byte] =
    getBytes(Charset.forName(charsetName))

  def getBytes(charset: Charset): Array[scala.Byte] = {
    val buf = charset.encode(thisString)
    val res = new Array[scala.Byte](buf.remaining())
    buf.get(res)
    res
  }

  def getChars(srcBegin: Int, srcEnd: Int, dst: Array[Char], dstBegin: Int): Unit = {
    val dstLength = dst.length // implies null check

    // Bounds checks on the source
    val count = srcEnd - srcBegin
    if (BoundsChecks.isStartCountEndInvalid(srcBegin, count, srcEnd, length())) {
      if (srcBegin < 0)
        charAt(srcBegin)
      if (srcEnd > length())
        charAt(srcEnd)
      charAt(-1)
    }

    /* Bounds checks on the destination.
     * Intuitively, they should throw ArrayIOOBE. However, in practice, the JVM
     * throws throws a StringIOOBE. We follow that behavior.
     */
    if (dstBegin < 0)
      "".charAt(dstBegin)
    if (dstBegin > dstLength - count)
      "".charAt(dstBegin + count)

    val offset = dstBegin - srcBegin
    var i = srcBegin
    while (i < srcEnd) {
      dst(i + offset) = charAt(i)
      i += 1
    }
  }

  def indexOf(ch: Int): Int =
    indexOf(Character.toString(ch))

  def indexOf(ch: Int, fromIndex: Int): Int =
    indexOf(Character.toString(ch), fromIndex)

  @inline
  def indexOf(str: String): Int = {
    LinkingInfo.linkTimeIf(moduleKind == WasmModule) {
      indexOf(str, 0)
    } {
      thisString.jsIndexOf(str)
    }
  }

  @inline
  def indexOf(str: String, fromIndex: Int): Int = {
    LinkingInfo.linkTimeIf(moduleKind == WasmModule) {
      indexOfImpl(str, fromIndex)
    } {
      thisString.jsIndexOf(str, fromIndex)
    }
  }

  private def indexOfImpl(str: String, fromIndex: Int): Int = {
    // scalastyle:off return
    val thisLen = thisString.length()
    val strLen = str.length()

    if (fromIndex >= thisLen) {
      if (strLen == 0) thisLen else -1
    } else {
      val start = if (fromIndex < 0) 0 else fromIndex
      var i = start
      while (i <= thisLen - strLen) {
        if (substringExistsAt(str, i))
          return i
        i += 1
      }
      -1
    }
    // scalastyle:on return
  }

  /** Tests whether the given `str` can be found at index `start` in this string.
   *
   *  This method assumes that 0 <= start and start + str.length() <= this.length().
   */
  @inline
  private def substringExistsAt(str: String, start: Int): scala.Boolean = {
    // scalastyle:off return
    val strLen = str.length()
    var i = 0
    while (i != strLen) {
      if (str.charAt(i) != this.charAt(start + i))
        return false
      i += 1
    }
    true
    // scalastyle:on return
  }

  /* Just returning this string is a valid implementation for `intern` in
   * JavaScript, since strings are primitive values. Therefore, value equality
   * and reference equality is the same.
   */
  @inline
  def intern(): String = thisString

  @inline
  override def isEmpty(): scala.Boolean = (this: AnyRef) eq ("": AnyRef)

  def lastIndexOf(ch: Int): Int =
    lastIndexOf(Character.toString(ch))

  def lastIndexOf(ch: Int, fromIndex: Int): Int =
    if (fromIndex < 0) -1
    else lastIndexOf(Character.toString(ch), fromIndex)

  @inline
  def lastIndexOf(str: String): Int = {
    LinkingInfo.linkTimeIf(moduleKind == WasmModule) {
      lastIndexOf(str, thisString.length())
    } {
      thisString.jsLastIndexOf(str)
    }
  }

  @inline
  def lastIndexOf(str: String, fromIndex: Int): Int = {
    if (fromIndex < 0) -1
    else {
      LinkingInfo.linkTimeIf(moduleKind == WasmModule) {
        lastIndexOfImpl(str, fromIndex)
      } {
        thisString.jsLastIndexOf(str, fromIndex)
      }
    }
  }

  private def lastIndexOfImpl(str: String, fromIndex: Int): Int = {
    // scalastyle:off return
    val thisLen = thisString.length()
    val strLen = str.length()

    var i = Math.min(fromIndex, thisLen - strLen)
    while (i >= 0) {
      if (substringExistsAt(str, i))
        return i
      i -= 1
    }
    -1
    // scalastyle:on return
  }

  @inline
  def matches(regex: String): scala.Boolean =
    Pattern.matches(regex, thisString)

  @inline // ignoreCase is most likely constant at call-site
  def regionMatches(ignoreCase: scala.Boolean, toffset: Int, other: String,
      ooffset: Int, len: Int): scala.Boolean = {
    if (ignoreCase)
      regionMatchesIgnoreCase(toffset, other, ooffset, len)
    else
      regionMatches(toffset, other, ooffset, len)
  }

  def regionMatches(toffset: Int, other: String, ooffset: Int,
      len: Int): scala.Boolean = {
    // scalastyle:off return

    val otherNonNull = requireNonNull(other)

    if (regionMachesOutOfBounds(toffset, otherNonNull, ooffset, len)) {
      false
    } else if (len <= 0) {
      true
    } else {
      // For strict equality, we can manipulate the char code units
      var i = 0
      while (i != len) {
        if (this.charAt(toffset + i) != otherNonNull.charAt(ooffset + i))
          return false
        i += 1
      }
      true
    }

    // scalastyle:on return
  }

  private def regionMatchesIgnoreCase(toffset: Int, other: String, ooffset: Int,
      len: Int): scala.Boolean = {
    // scalastyle:off return

    val otherNonNull = requireNonNull(other)

    if (regionMachesOutOfBounds(toffset, otherNonNull, ooffset, len)) {
      false
    } else if (len <= 0) {
      true
    } else {
      // When ignoring case, we have to work by code point
      var i = 0
      while (i != len) {
        val thisCP = this.codePointAt(toffset + i)
        if (caseFold(thisCP) != caseFold(otherNonNull.codePointAt(ooffset + i)))
          return false
        i += Character.charCount(thisCP)
      }
      true
    }

    // scalastyle:on return
  }

  /** Special bounds-check for `regionMatches`.
   *
   *  We must tolerate `len < 0`, so the regular tests in BoundsChecks do not apply.
   */
  @inline
  private def regionMachesOutOfBounds(toffset: Int, other: String, ooffset: Int,
      len: Int): scala.Boolean = {
    ((toffset | ooffset) < 0) ||
    (len > this.length() - toffset) ||
    (len > other.length() - ooffset)
  }

  def repeat(count: Int): String = {
    if (count < 0)
      throw new IllegalArgumentException

    LinkingInfo.linkTimeIf(moduleKind != WasmModule && esVersion >= ESVersion.ES2015) {
      /* This will throw a `js.RangeError` if `count` is too large, instead of
       * an `OutOfMemoryError`. That's fine because the behavior of `repeat` is
       * not specified for `count` too large.
       */
      this.asInstanceOf[js.Dynamic].repeat(count).asInstanceOf[String]
    } {
      if (thisString == "" || count == 0) {
        ""
      } else if (thisString.length > (Int.MaxValue / count)) {
        throw new OutOfMemoryError
      } else {
        var str = thisString
        val resultLength = thisString.length * count
        var remainingIters = 31 - Integer.numberOfLeadingZeros(count)
        while (remainingIters > 0) {
          str += str
          remainingIters -= 1
        }
        str += str.substring(0, resultLength - str.length)
        str
      }
    }
  }

  def replace(oldChar: Char, newChar: Char): String = {
    // Dedicated implementation to avoid working on indexOf's with Strings

    if (newChar == oldChar) {
      // Experimentally, the JVM returns the same string if the chars are identical.
      thisString
    } else {
      val len = length()
      var pos = 0
      while (pos != len && charAt(pos) != oldChar)
        pos += 1
      if (pos == len) {
        /* The JavaDoc specifically says that the same string is returned if
         * oldChar is not found at all. We cannot observe the difference in
         * Scala.js, because equal strings compare eq as well, but it can
         * result in a different performance profile.
         */
        thisString
      } else {
        var result = substring(0, pos)
        while ({
          // do
          pos += 1
          val prevPos = pos
          while (pos != len && charAt(pos) != oldChar)
            pos += 1
          result = result + newChar + substring(prevPos, pos)
          // while
          pos != len
        }) ()
        result
      }
    }
  }

  @inline // because the arguments are most likely String's at call site
  def replace(target: CharSequence, replacement: CharSequence): String =
    replaceImpl(target.toString(), replacement.toString())

  private def replaceImpl(target: String, replacement: String): String = {
    if (replacement == target) {
      // Experimentally, the JVM returns the same string if the inputs are identical.
      thisString
    } else if (target.isEmpty()) {
      replaceImplEmptyTarget(replacement)
    } else {
      val len = length()
      var pos = indexOf(target)
      if (pos < 0) {
        /* Unlike for replace(char, char), the JavaDoc does not specify to
         * return the same string. However, experimentally, the JVM does.
         */
        thisString
      } else {
        val targetLength = target.length()
        var result = substring(0, pos)
        while ({
          val prevPos = pos + targetLength
          pos = indexOf(target, prevPos)
          if (pos < 0)
            pos = len
          result = result + replacement + substring(prevPos, pos)
          pos != len
        }) ()
        result
      }
    }
  }

  /** Slow path for replaceImpl when the target is empty.
   *
   *  The iteration must handle indices differently enough not to burden the
   *  regular case with it.
   */
  private def replaceImplEmptyTarget(replacement: String): String = {
    var result = replacement
    for (i <- 0 until length())
      result = result + charAt(i) + replacement
    result
  }

  def replaceAll(regex: String, replacement: String): String =
    Pattern.compile(regex).matcher(thisString).replaceAll(replacement)

  def replaceFirst(regex: String, replacement: String): String =
    Pattern.compile(regex).matcher(thisString).replaceFirst(replacement)

  @inline
  def split(regex: String): Array[String] =
    split(regex, 0)

  def split(regex: String, limit: Int): Array[String] =
    Pattern.compile(regex).split(thisString, limit)

  @inline
  def startsWith(prefix: String): scala.Boolean = {
    LinkingInfo.linkTimeIf(moduleKind == WasmModule) {
      prefix.length() <= this.length() && substringExistsAt(prefix, 0)
    } {
      if (LinkingInfo.esVersion >= ESVersion.ES2015) {
        thisString.asInstanceOf[js.Dynamic]
          .startsWith(requireNonNull(prefix))
          .asInstanceOf[scala.Boolean]
      } else {
        thisString.jsSubstring(0, prefix.length()) == prefix
      }
    }
  }

  @inline
  def startsWith(prefix: String, toffset: Int): scala.Boolean = {
    /* If `prefix == null` and the offset is out of bounds, the result is not
     * clearly specified. The JavaDoc could be interpreted as either returning
     * false or throwing. The JVM is inconsistent. On Temurin, it returns
     * `false` for a negative `toffset`, but throws an NPE for
     * `toffset >= this.length()`.
     *
     * Since our NPEs are UB, we choose to be maximally tolerant. We want to
     * delay the UB until there is no other choice. This guarantees that *if*
     * the JVM returns `false`, *then* we don't run into UB. We run into UB
     * *only if* the JVM throws an NPE (but not always).
     */

    !BoundsChecks.isIndexInclusiveInvalid(toffset, length()) && {
      LinkingInfo.linkTimeIf(moduleKind == WasmModule) {
        prefix.length() <= this.length() - toffset && substringExistsAt(prefix, toffset)
      } {
        if (LinkingInfo.esVersion >= ESVersion.ES2015) {
          thisString.asInstanceOf[js.Dynamic]
            .startsWith(requireNonNull(prefix), toffset)
            .asInstanceOf[scala.Boolean]
        } else {
          thisString.jsSubstring(toffset, toffset + prefix.length()) == prefix
        }
      }
    }
  }

  @inline
  def subSequence(beginIndex: Int, endIndex: Int): CharSequence =
    substring(beginIndex, endIndex)

  // Wasm-with-JS intrinsic
  @inline
  def substring(beginIndex: Int): String = {
    LinkingInfo.linkTimeIf(moduleKind == WasmModule) {
      this.substring(beginIndex, thisString.length)
    } {
      if (BoundsChecks.isIndexInclusiveInvalid(beginIndex, length()))
        charAt(beginIndex)

      thisString.jsSubstring(beginIndex)
    }
  }

  // Wasm-with-JS intrinsic
  @inline
  def substring(beginIndex: Int, endIndex: Int): String = {
    val count = endIndex - beginIndex
    if (BoundsChecks.isStartCountEndInvalid(beginIndex, count, endIndex, length())) {
      if (beginIndex < 0)
        charAt(beginIndex)
      if (endIndex < beginIndex)
        charAt(-1)
      charAt(endIndex)
    }

    LinkingInfo.linkTimeIf(moduleKind == WasmModule) {
      var result: String = ""
      var i = beginIndex
      while (i < endIndex) {
        result += thisString.charAt(i)
        i += 1
      }
      result
    } {
      thisString.jsSubstring(beginIndex, endIndex)
    }
  }

  def toCharArray(): Array[Char] = {
    val len = length()
    val result = new Array[Char](len)
    var i = 0
    while (i < len) {
      result(i) = charAt(i)
      i += 1
    }
    result
  }

  /* toLowerCase() and toUpperCase()
   *
   * The overloads without an explicit locale use the default locale, which is
   * the root locale by specification. They are implemented by direct
   * delegation to ECMAScript's `toLowerCase()` and `toUpperCase()`, which are
   * specified as locale-insensitive, therefore equivalent to the root locale.
   *
   * It turns out virtually every locale behaves in the same way as the root
   * locale for default case algorithms. Only Lithuanian (lt), Turkish (tr)
   * and Azeri (az) have different behaviors.
   *
   * The overloads with a `Locale` specifically test for those three languages
   * and delegate to dedicated methods to handle them. Those methods start by
   * handling their respective special cases, then delegate to the locale-
   * insensitive version. The special cases are specified in the Unicode
   * reference file at
   *
   *   https://unicode.org/Public/13.0.0/ucd/SpecialCasing.txt
   *
   * That file first contains a bunch of locale-insensitive special cases,
   * which we do not need to handle. Only the last two sections about locale-
   * sensitive special-cases are important for us.
   *
   * Some of the rules are further context-sensitive, using predicates that are
   * defined in Section 3.13 "Default Case Algorithms" of the Unicode Standard,
   * available at
   *
   *   http://www.unicode.org/versions/Unicode13.0.0/
   *
   * We based the implementations on Unicode 13.0.0. It is worth noting that
   * there has been no non-comment changes in the SpecialCasing.txt file
   * between Unicode 4.1.0 and 13.0.0 (perhaps even earlier; the version 4.1.0
   * is the earliest that is easily accessible).
   */

  def toLowerCase(locale: Locale): String = {
    locale.getLanguage() match {
      case "lt"        => toLowerCaseLithuanian()
      case "tr" | "az" => toLowerCaseTurkishAndAzeri()
      case _           => toLowerCase()
    }
  }

  private def toLowerCaseLithuanian(): String = {
    /* Relevant excerpt from SpecialCasing.txt
     *
     * # Lithuanian
     *
     * # Lithuanian retains the dot in a lowercase i when followed by accents.
     *
     * [...]
     *
     * # Introduce an explicit dot above when lowercasing capital I's and J's
     * # whenever there are more accents above.
     * # (of the accents used in Lithuanian: grave, acute, tilde above, and ogonek)
     *
     * 0049; 0069 0307; 0049; 0049; lt More_Above; # LATIN CAPITAL LETTER I
     * 004A; 006A 0307; 004A; 004A; lt More_Above; # LATIN CAPITAL LETTER J
     * 012E; 012F 0307; 012E; 012E; lt More_Above; # LATIN CAPITAL LETTER I WITH OGONEK
     * 00CC; 0069 0307 0300; 00CC; 00CC; lt; # LATIN CAPITAL LETTER I WITH GRAVE
     * 00CD; 0069 0307 0301; 00CD; 00CD; lt; # LATIN CAPITAL LETTER I WITH ACUTE
     * 0128; 0069 0307 0303; 0128; 0128; lt; # LATIN CAPITAL LETTER I WITH TILDE
     */

    /* Tests whether we are in an `More_Above` context.
     * From Table 3.17 in the Unicode standard:
     * - Description: C is followed by a character of combining class
     *   230 (Above) with no intervening character of combining class 0 or
     *   230 (Above).
     * - Regex, after C: [^\p{ccc=230}\p{ccc=0}]*[\p{ccc=230}]
     */
    def moreAbove(i: Int): scala.Boolean = {
      import Character._
      val len = length()

      @tailrec def loop(j: Int): scala.Boolean = {
        if (j == len) {
          false
        } else {
          val cp = this.codePointAt(j)
          combiningClassNoneOrAboveOrOther(cp) match {
            case CombiningClassIsNone  => false
            case CombiningClassIsAbove => true
            case _                     => loop(j + charCount(cp))
          }
        }
      }

      loop(i + 1)
    }

    val preprocessed = replaceCharsAtIndex { i =>
      (this.charAt(i): @switch) match {
        case '\u0049' if moreAbove(i) => "\u0069\u0307"
        case '\u004A' if moreAbove(i) => "\u006A\u0307"
        case '\u012E' if moreAbove(i) => "\u012F\u0307"
        case '\u00CC'                 => "\u0069\u0307\u0300"
        case '\u00CD'                 => "\u0069\u0307\u0301"
        case '\u0128'                 => "\u0069\u0307\u0303"
        case _                        => null
      }
    }

    preprocessed.toLowerCase()
  }

  private def toLowerCaseTurkishAndAzeri(): String = {
    /* Relevant excerpt from SpecialCasing.txt
     *
     * # Turkish and Azeri
     *
     * # I and i-dotless; I-dot and i are case pairs in Turkish and Azeri
     * # The following rules handle those cases.
     *
     * 0130; 0069; 0130; 0130; tr; # LATIN CAPITAL LETTER I WITH DOT ABOVE
     * 0130; 0069; 0130; 0130; az; # LATIN CAPITAL LETTER I WITH DOT ABOVE
     *
     * # When lowercasing, remove dot_above in the sequence I + dot_above, which will turn into i.
     * # This matches the behavior of the canonically equivalent I-dot_above
     *
     * 0307; ; 0307; 0307; tr After_I; # COMBINING DOT ABOVE
     * 0307; ; 0307; 0307; az After_I; # COMBINING DOT ABOVE
     *
     * # When lowercasing, unless an I is before a dot_above, it turns into a dotless i.
     *
     * 0049; 0131; 0049; 0049; tr Not_Before_Dot; # LATIN CAPITAL LETTER I
     * 0049; 0131; 0049; 0049; az Not_Before_Dot; # LATIN CAPITAL LETTER I
     */

    /* Tests whether we are in an `After_I` context.
     * From Table 3.17 in the Unicode standard:
     * - Description: There is an uppercase I before C, and there is no
     *   intervening combining character class 230 (Above) or 0.
     * - Regex, before C: [I]([^\p{ccc=230}\p{ccc=0}])*
     */
    def afterI(i: Int): scala.Boolean = {
      val j = skipCharsWithCombiningClassOtherThanNoneOrAboveBackwards(i)
      j > 0 && charAt(j - 1) == 'I'
    }

    /* Tests whether we are in an `Before_Dot` context.
     * From Table 3.17 in the Unicode standard:
     * - Description: C is followed by combining dot above (U+0307). Any
     *   sequence of characters with a combining class that is neither 0 nor
     *   230 may intervene between the current character and the combining dot
     *   above.
     * - Regex, after C: ([^\p{ccc=230}\p{ccc=0}])*[\u0307]
     */
    def beforeDot(i: Int): scala.Boolean = {
      val j = skipCharsWithCombiningClassOtherThanNoneOrAboveForwards(i + 1)
      j != length() && charAt(j) == '\u0307'
    }

    val preprocessed = replaceCharsAtIndex { i =>
      (this.charAt(i): @switch) match {
        case '\u0130'                  => "\u0069"
        case '\u0307' if afterI(i)     => ""
        case '\u0049' if !beforeDot(i) => "\u0131"
        case _                         => null
      }
    }

    preprocessed.toLowerCase()
  }

  @inline
  def toLowerCase(): String = linkTimeIf(moduleKind == WasmModule) {
    UnicodeData.fullToLowerCase(thisString)
  } {
    this.asInstanceOf[js.Dynamic].toLowerCase().asInstanceOf[String]
  }

  def toUpperCase(locale: Locale): String = {
    locale.getLanguage() match {
      case "lt"        => toUpperCaseLithuanian()
      case "tr" | "az" => toUpperCaseTurkishAndAzeri()
      case _           => toUpperCase()
    }
  }

  private def toUpperCaseLithuanian(): String = {
    /* Relevant excerpt from SpecialCasing.txt
     *
     * # Lithuanian
     *
     * # Lithuanian retains the dot in a lowercase i when followed by accents.
     *
     * # Remove DOT ABOVE after "i" with upper or titlecase
     *
     * 0307; 0307; ; ; lt After_Soft_Dotted; # COMBINING DOT ABOVE
     */

    /* Tests whether we are in an `After_Soft_Dotted` context.
     * From Table 3.17 in the Unicode standard:
     * - Description: There is a Soft_Dotted character before C, with no
     *   intervening character of combining class 0 or 230 (Above).
     * - Regex, before C: [\p{Soft_Dotted}]([^\p{ccc=230} \p{ccc=0}])*
     *
     * According to https://unicode.org/Public/13.0.0/ucd/PropList.txt, there
     * are 44 code points with the Soft_Dotted property. However,
     * experimentation on the JVM reveals that the JDK (8 and 14 were tested)
     * only recognizes 8 code points when deciding whether to remove the 0x0307
     * code points. The following script reproduces the list:

for (cp <- 0 to Character.MAX_CODE_POINT) {
  val input = new String(Array(cp, 0x0307, 0x0301), 0, 3)
  val output = input.toUpperCase(new java.util.Locale("lt"))
  if (!output.contains('\u0307'))
    println(cp.toHexString)
}

     */
    def afterSoftDotted(i: Int): scala.Boolean = {
      val j = skipCharsWithCombiningClassOtherThanNoneOrAboveBackwards(i)
      j > 0 && (codePointBefore(j) match {
        case 0x0069 | 0x006a | 0x012f | 0x0268 | 0x0456 | 0x0458 | 0x1e2d | 0x1ecb => true
        case _                                                                     => false
      })
    }

    val preprocessed = replaceCharsAtIndex { i =>
      (this.charAt(i): @switch) match {
        case '\u0307' if afterSoftDotted(i) => ""
        case _                              => null
      }
    }

    preprocessed.toUpperCase()
  }

  private def toUpperCaseTurkishAndAzeri(): String = {
    /* Relevant excerpt from SpecialCasing.txt
     *
     * # Turkish and Azeri
     *
     * # When uppercasing, i turns into a dotted capital I
     *
     * 0069; 0069; 0130; 0130; tr; # LATIN SMALL LETTER I
     * 0069; 0069; 0130; 0130; az; # LATIN SMALL LETTER I
     */

    val preprocessed = replaceCharsAtIndex { i =>
      (this.charAt(i): @switch) match {
        case '\u0069' => "\u0130"
        case _        => null
      }
    }

    preprocessed.toUpperCase()
  }

  @inline
  def toUpperCase(): String = linkTimeIf(moduleKind == WasmModule) {
    UnicodeData.fullToUpperCase(thisString)
  } {
    this.asInstanceOf[js.Dynamic].toUpperCase().asInstanceOf[String]
  }

  /** Replaces special characters in this string (possibly in special contexts)
   *  by dedicated strings.
   *
   *  This method encodes the general pattern of
   *
   *  - `toLowerCaseLithuanian()`
   *  - `toLowerCaseTurkishAndAzeri()`
   *  - `toUpperCaseLithuanian()`
   *  - `toUpperCaseTurkishAndAzeri()`
   *
   *  @param replacementAtIndex
   *    A function from index to `String | Null`, which should return a special
   *    replacement string for the character at the given index, or `null` if
   *    the character at the given index is not special.
   */
  @inline
  private def replaceCharsAtIndex(replacementAtIndex: IntFunction[String]): String = {
    var prep = ""
    val len = this.length()
    var i = 0
    var startOfSegment = 0

    while (i != len) {
      val replacement = replacementAtIndex(i)
      if (replacement != null) {
        prep += this.substring(startOfSegment, i)
        prep += replacement
        startOfSegment = i + 1
      }
      i += 1
    }

    if (startOfSegment == 0)
      thisString // opt: no character needed replacing, directly return the original string
    else
      prep + this.substring(startOfSegment, i)
  }

  private def skipCharsWithCombiningClassOtherThanNoneOrAboveForwards(i: Int): Int = {
    // scalastyle:off return
    import Character._
    val len = length()
    var j = i
    while (j != len) {
      val cp = this.codePointAt(j)
      if (combiningClassNoneOrAboveOrOther(cp) != CombiningClassIsOther)
        return j
      j += charCount(cp)
    }
    j
    // scalastyle:on return
  }

  private def skipCharsWithCombiningClassOtherThanNoneOrAboveBackwards(i: Int): Int = {
    // scalastyle:off return
    import Character._
    var j = i
    while (j > 0) {
      val cp = this.codePointBefore(j)
      if (combiningClassNoneOrAboveOrOther(cp) != CombiningClassIsOther)
        return j
      j -= charCount(cp)
    }
    0
    // scalastyle:on return
  }

  def trim(): String = {
    val len = length()
    var start = 0
    while (start != len && charAt(start) <= ' ')
      start += 1
    if (start == len) {
      ""
    } else {
      /* If we get here, 0 <= start < len, so the original string is not empty.
       * We also know that charAt(start) > ' '.
       */
      var end = len
      while (charAt(end - 1) <= ' ') // no need for a bounds check here since charAt(start) > ' '
        end -= 1
      if (start == 0 && end == len) thisString
      else substring(start, end)
    }
  }

  def stripLeading(): String = {
    val len = length()
    var idx = 0
    while (idx < len && Character.isWhitespace(charAt(idx)))
      idx += 1
    substring(idx)
  }

  def stripTrailing(): String = {
    val len = length()
    var idx = len - 1
    while (idx >= 0 && Character.isWhitespace(charAt(idx)))
      idx -= 1
    substring(0, idx + 1)
  }

  def strip(): String = {
    val len = length()
    var leading = 0
    while (leading < len && Character.isWhitespace(charAt(leading)))
      leading += 1
    if (leading == len) {
      ""
    } else {
      var trailing = len
      while (Character.isWhitespace(charAt(trailing - 1)))
        trailing -= 1
      if (leading == 0 && trailing == len) thisString
      else substring(leading, trailing)
    }
  }

  def isBlank(): scala.Boolean = {
    val len = length()
    var start = 0
    while (start != len && Character.isWhitespace(charAt(start)))
      start += 1
    start == len
  }

  def indent(n: Int): String = {
    def forEachLn(f: Function[String, String]): String = {
      var out = ""
      val len = length()
      var idx = 0
      var last = 0
      while (idx != len) {
        val c = charAt(idx)
        if (c == '\n' || c == '\r') {
          out = out + f(substring(last, idx)) + '\n'
          if (c == '\r' && idx + 1 < len && charAt(idx + 1) == '\n')
            idx += 1
          last = idx + 1
        }
        idx += 1
      }
      if (last != len)
        out = out + f(substring(last)) + '\n'
      out
    }

    if (n < 0) {
      forEachLn { l =>
        // n is negative here
        var idx = 0
        val lim = if (l.length() <= -n) l.length() else -n
        while (idx < lim && Character.isWhitespace(l.charAt(idx)))
          idx += 1
        l.substring(idx)
      }
    } else {
      val padding = " ".asInstanceOf[_String].repeat(n)
      forEachLn(padding + _)
    }
  }

  @noinline
  def stripIndent(): String =
    stripGivenIndent(determineIndent())

  /** Computes the "minimum indentation" for `stripIndent()`. */
  @inline // single call site
  private def determineIndent(): Int = {
    val len = length()
    var minIndent = Int.MaxValue
    var currentLineLeading = 0
    var i = 0
    while (i != len) {
      val c = charAt(i)
      if (c == '\n' || c == '\r') {
        /* Reset currentLineLeading for the next line.
         * We will come here in the middle of a \r\n pair, but that is a no-op.
         * If the line was entirely blank, this ignores it, as intended.
         */
        currentLineLeading = 0
      } else if (currentLineLeading < 0) {
        // Past leading whitespace of this line; keep going
      } else if (Character.isWhitespace(c)) {
        // Still in the initial whitespace streak
        currentLineLeading += 1
      } else {
        // End of streak; update `minIndent`
        if (currentLineLeading < minIndent)
          minIndent = currentLineLeading
        currentLineLeading = -1 // not in the leading whitespace anymore
      }
      i += 1
    }
    if (currentLineLeading >= 0 && currentLineLeading < minIndent) {
      // We must count the last line even if blank
      minIndent = currentLineLeading
    }

    if (minIndent == Int.MaxValue)
      0
    else
      minIndent
  }

  /** Performs the changes for `stripIndent()`, assuming `indent` whitespace
   *  characters to remove.
   *
   *  This method assumes that all lines start with at least `indent`
   *  whitespace characters, or are entirely blank.
   *
   *  Blank lines are emptied. Trailing whitespace is removed. All newline
   *  combinations are normalized to LF.
   */
  @inline // single call site
  private def stripGivenIndent(indent: Int): String = {
    val len = length()

    /* Find the end of the line starting at index `i`.
     * If it ends in a \r\n sequence, returns the position of the \n character.
     * Otherwise, return the position of the (unique) \r or \n character.
     */
    @inline @tailrec
    def seekEOL(i: Int): Int = {
      if (i == len) {
        // end of string
        i
      } else {
        val c = charAt(i)
        if (c == '\n') {
          // end of line with LF
          i
        } else if (c == '\r') {
          // end of line with CR or CRLF
          val iPlus1 = i + 1
          if (iPlus1 != len && charAt(iPlus1) == '\n')
            iPlus1
          else
            i
        } else {
          // not the end of the line
          seekEOL(i + 1)
        }
      }
    }

    var out = ""
    var i = 0

    while (i != len) {
      /* Find the bounds of the current line.
       * We must start seeking at `i`, not `startOfDedentedLine`, in case it is
       * a blank line shorter than the `indent`.
       */
      val startOfDedentedLine = i + indent
      i = seekEOL(i)

      if (startOfDedentedLine >= i) {
        // This must be a blank line; ignore
      } else {
        /* Find the start of the trailing whitespace characters.
         * If the line ended in CRLF, this goes back across the CR as well.
         */
        var trailingWS = i
        while (trailingWS != startOfDedentedLine && Character.isWhitespace(charAt(trailingWS - 1)))
          trailingWS -= 1

        // Send the segment [startOfDedentedLine, trailingWS) to the output
        out += substring(startOfDedentedLine, trailingWS)
      }

      // Add a new line and move to the next line, unless this is the last line
      if (i != len) {
        out += '\n'
        i += 1
      }
    }

    out
  }

  def translateEscapes(): String = {
    def isOctalDigit(c: Char): scala.Boolean = c >= '0' && c <= '7'
    def isValidIndex(n: Int): scala.Boolean = n < length()
    var i = 0
    var result = ""
    while (i < length()) {
      if (charAt(i) == '\\') {
        if (isValidIndex(i + 1)) {
          charAt(i + 1) match {
            // <line-terminator>, so CR(\r), LF(\n), or CRLF(\r\n)
            case '\r' if isValidIndex(i + 2) && charAt(i + 2) == '\n' =>
              i += 1 // skip \r and \n and discard, so 2+1 chars
            case '\r' | '\n' => // skip and discard

            // normal one char escapes
            case 'b'  => result += "\b"
            case 't'  => result += "\t"
            case 'n'  => result += "\n"
            case 'f'  => result += "\f"
            case 'r'  => result += "\r"
            case 's'  => result += " "
            case '"'  => result += "\""
            case '\'' => result += "\'"
            case '\\' => result += "\\"

            // we're parsing octal now, as per JLS-3, we got three cases:
            // 1) [0-3][0-7][0-7]
            case a @ ('0' | '1' | '2' | '3')
                if isValidIndex(i + 3) && isOctalDigit(charAt(i + 2)) &&
                  isOctalDigit(charAt(i + 3)) =>
              val codePoint =
                ((a - '0') * 64) + ((charAt(i + 2) - '0') * 8) + (charAt(i + 3) - '0')
              result += codePoint.toChar
              i += 2 // skip two other numbers, so 2+2 chars
              // 2) [0-7][0-7]
            case a if isOctalDigit(a) && isValidIndex(i + 2) && isOctalDigit(charAt(i + 2)) =>
              val codePoint = ((a - '0') * 8) + (charAt(i + 2) - '0')
              result += codePoint.toChar
              i += 1 // skip one other number, so 2+1 chars
              // 3) [0-7]
            case a if isOctalDigit(a) =>
              val codePoint = a - '0'
              result += codePoint.toChar
              // bad escape otherwise, this catches everything else including the Unicode ones
            case bad =>
              throw new IllegalArgumentException(s"Illegal escape: `\\$bad`")
          }
          // skip ahead 2 chars (\ and the escape char) at minimum, cases above can add more if needed
          i += 2
        } else {
          throw new IllegalArgumentException("Illegal escape: `\\(end-of-string)`")
        }
      } else {
        result += charAt(i)
        i += 1
      }
    }
    result
  }

  def transform[R](f: java.util.function.Function[String, R]): R =
    f.apply(thisString)

  @inline
  override def toString(): String =
    thisString
}

object _String { // scalastyle:ignore
  /** How many chars, or code points, `new String` gives to
   *  String.fromCharCode at a time: far fewer than the arguments JS engines
   *  accept in a call, even with two chars for each code point.
   */
  private final val NewFromCharsSliceSize = 4096

  final lazy val CASE_INSENSITIVE_ORDER: Comparator[String] = {
    new Comparator[String] with Serializable {
      def compare(o1: String, o2: String): Int = o1.compareToIgnoreCase(o2)
    }
  }

  @inline private[java] def fromString(s: String): _String =
    s.asInstanceOf[_String]

  // Constructors

  def `new`(): String = ""

  def `new`(value: Array[Char]): String =
    `new`(value, 0, value.length)

  def `new`(value: Array[Char], offset: Int, count: Int): String = {
    val end = checkBoundsForNewFromArray(offset, count, value.length)

    LinkingInfo.linkTimeIf(moduleKind == WasmModule) {
      var result = ""
      var i = offset
      while (i != end) {
        result += value(i).toString
        i += 1
      }
      result
    } {
      /* Appending the chars one at a time takes more than linear time for
       * large arrays, and is slower from about 5 chars. Up to 8 chars, we
       * call String.fromCharCode directly with as many arguments. Above, we
       * give it slices of the array, small enough that no call gets more
       * arguments than JS engines accept (#2553).
       */
      @inline def code(k: Int): Int = value(offset + k).toInt

      (count: @switch) match {
        case 0 =>
          ""
        case 1 =>
          js.Dynamic.global.String
            .fromCharCode(code(0))
            .asInstanceOf[String]
        case 2 =>
          js.Dynamic.global.String
            .fromCharCode(code(0), code(1))
            .asInstanceOf[String]
        case 3 =>
          js.Dynamic.global.String
            .fromCharCode(code(0), code(1), code(2))
            .asInstanceOf[String]
        case 4 =>
          js.Dynamic.global.String
            .fromCharCode(code(0), code(1), code(2), code(3))
            .asInstanceOf[String]
        case 5 =>
          js.Dynamic.global.String
            .fromCharCode(code(0), code(1), code(2), code(3), code(4))
            .asInstanceOf[String]
        case 6 =>
          js.Dynamic.global.String
            .fromCharCode(code(0), code(1), code(2), code(3), code(4), code(5))
            .asInstanceOf[String]
        case 7 =>
          js.Dynamic.global.String
            .fromCharCode(code(0), code(1), code(2), code(3), code(4), code(5), code(6))
            .asInstanceOf[String]
        case 8 =>
          js.Dynamic.global.String
            .fromCharCode(code(0), code(1), code(2), code(3), code(4), code(5), code(6), code(7))
            .asInstanceOf[String]
        case _ =>
          var result = ""
          var i = offset
          while (i != end) {
            val sliceEnd = Math.min(i + NewFromCharsSliceSize, end)
            val charCodes = new js.Array[Int](sliceEnd - i)
            var j = i
            while (j != sliceEnd) {
              charCodes(j - i) = value(j).toInt
              j += 1
            }
            result += js.Dynamic.global.String.fromCharCode
              .applyDynamic("apply")(null, charCodes)
              .asInstanceOf[String]
            i = sliceEnd
          }
          result
      }
    }
  }

  def `new`(bytes: Array[scala.Byte]): String =
    `new`(bytes, Charset.defaultCharset())

  def `new`(bytes: Array[scala.Byte], charsetName: String): String =
    `new`(bytes, Charset.forName(charsetName))

  def `new`(bytes: Array[scala.Byte], charset: Charset): String =
    charset.decode(ByteBuffer.wrap(bytes)).toString()

  def `new`(bytes: Array[scala.Byte], offset: Int, length: Int): String =
    `new`(bytes, offset, length, Charset.defaultCharset())

  def `new`(bytes: Array[scala.Byte], offset: Int, length: Int,
      charsetName: String): String = {
    `new`(bytes, offset, length, Charset.forName(charsetName))
  }

  def `new`(bytes: Array[scala.Byte], offset: Int, length: Int,
      charset: Charset): String = {
    charset.decode(ByteBuffer.wrap(bytes, offset, length)).toString()
  }

  def `new`(codePoints: Array[Int], offset: Int, count: Int): String = {
    val end = checkBoundsForNewFromArray(offset, count, codePoints.length)

    LinkingInfo.linkTimeIf(moduleKind == WasmModule) {
      appendCodePoints(codePoints, offset, end)
    } {
      /* As for chars above. A code point outside the BMP takes two chars, so
       * up to 8 code points we call String.fromCharCode directly only if they
       * are all in the BMP, and append them one at a time otherwise.
       */
      @inline def cp(k: Int): Int = codePoints(offset + k)
      @inline def inBMP(bits: Int): scala.Boolean = (bits >>> 16) == 0

      (count: @switch) match {
        case 0 =>
          ""
        case 1 if inBMP(cp(0)) =>
          js.Dynamic.global.String
            .fromCharCode(cp(0))
            .asInstanceOf[String]
        case 2 if inBMP(cp(0) | cp(1)) =>
          js.Dynamic.global.String
            .fromCharCode(cp(0), cp(1))
            .asInstanceOf[String]
        case 3 if inBMP(cp(0) | cp(1) | cp(2)) =>
          js.Dynamic.global.String
            .fromCharCode(cp(0), cp(1), cp(2))
            .asInstanceOf[String]
        case 4 if inBMP(cp(0) | cp(1) | cp(2) | cp(3)) =>
          js.Dynamic.global.String
            .fromCharCode(cp(0), cp(1), cp(2), cp(3))
            .asInstanceOf[String]
        case 5 if inBMP(cp(0) | cp(1) | cp(2) | cp(3) | cp(4)) =>
          js.Dynamic.global.String
            .fromCharCode(cp(0), cp(1), cp(2), cp(3), cp(4))
            .asInstanceOf[String]
        case 6 if inBMP(cp(0) | cp(1) | cp(2) | cp(3) | cp(4) | cp(5)) =>
          js.Dynamic.global.String
            .fromCharCode(cp(0), cp(1), cp(2), cp(3), cp(4), cp(5))
            .asInstanceOf[String]
        case 7 if inBMP(cp(0) | cp(1) | cp(2) | cp(3) | cp(4) | cp(5) | cp(6)) =>
          js.Dynamic.global.String
            .fromCharCode(cp(0), cp(1), cp(2), cp(3), cp(4), cp(5), cp(6))
            .asInstanceOf[String]
        case 8 if inBMP(cp(0) | cp(1) | cp(2) | cp(3) | cp(4) | cp(5) | cp(6) | cp(7)) =>
          js.Dynamic.global.String
            .fromCharCode(cp(0), cp(1), cp(2), cp(3), cp(4), cp(5), cp(6), cp(7))
            .asInstanceOf[String]
        case _ if count <= 8 =>
          appendCodePoints(codePoints, offset, end)
        case _ =>
          var result = ""
          var i = offset
          while (i != end) {
            val sliceEnd = Math.min(i + NewFromCharsSliceSize, end)
            // One char per code point; a surrogate pair appends one more.
            val charCodes = new js.Array[Int](sliceEnd - i)
            var k = 0
            var j = i
            while (j != sliceEnd) {
              val codePoint = codePoints(j)
              if (inBMP(codePoint)) {
                charCodes(k) = codePoint
                k += 1
              } else {
                if (!Character.isValidCodePoint(codePoint))
                  throw new IllegalArgumentException()
                charCodes(k) = Character.highSurrogate(codePoint).toInt
                charCodes(k + 1) = Character.lowSurrogate(codePoint).toInt
                k += 2
              }
              j += 1
            }
            result += js.Dynamic.global.String.fromCharCode
              .applyDynamic("apply")(null, charCodes)
              .asInstanceOf[String]
            i = sliceEnd
          }
          result
      }
    }
  }

  private def appendCodePoints(codePoints: Array[Int], offset: Int, end: Int): String = {
    var result = ""
    var i = offset
    while (i != end) {
      result += Character.toString(codePoints(i))
      i += 1
    }
    result
  }

  def `new`(original: String): String =
    requireNonNull(original)

  def `new`(buffer: java.lang.StringBuffer): String =
    buffer.toString

  def `new`(builder: java.lang.StringBuilder): String =
    builder.toString

  /** Checks bounds and returns `offset + count`, the end offset. */
  @inline
  private def checkBoundsForNewFromArray(offset: Int, count: Int, arrayLength: Int): Int = {
    /* Publicly specified as throwing an IndexOutOfBoundsException.
     * Intuitively, should throw an ArrayIOOBE. However, in practice, the JVM
     * throws a StringIOOBE. We replicate that behavior.
     */
    val endOffset = offset + count
    if (BoundsChecks.isStartCountEndInvalid(offset, count, endOffset, arrayLength)) {
      if (BoundsChecks.isIndexInvalid(offset, arrayLength))
        "".charAt(offset)
      if (count < 0)
        "".charAt(count)
      "".charAt(endOffset - 1)
    }
    endOffset
  }

  // Static methods (aka methods on the companion object)

  def valueOf(b: scala.Boolean): String = b.toString()
  def valueOf(c: scala.Char): String = c.toString()
  def valueOf(i: scala.Int): String = i.toString()
  def valueOf(l: scala.Long): String = l.toString()
  def valueOf(f: scala.Float): String = f.toString()
  def valueOf(d: scala.Double): String = d.toString()

  @inline def valueOf(obj: Object): String =
    "" + obj // if (obj eq null), returns "null"

  def valueOf(data: Array[Char]): String =
    valueOf(data, 0, data.length)

  def valueOf(data: Array[Char], offset: Int, count: Int): String =
    `new`(data, offset, count)

  def format(format: String, args: Array[AnyRef]): String =
    new java.util.Formatter().format(format, args).toString()

  def format(l: Locale, format: String, args: Array[AnyRef]): String =
    new java.util.Formatter(l).format(format, args).toString()

}
