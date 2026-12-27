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

package java.util.regex

import scala.annotation.{switch, tailrec}

import java.lang.Boolean.{toInt => boolToInt}
import java.lang.UnicodeData.{CodePointSet, simpleCaseFoldLoop}

import java.util.{Arrays, ArrayList, HashMap, HashSet}
import java.util.ScalaOps._
import java.util.function.{Function, IntPredicate, Supplier}

import scala.scalajs.LinkingInfo

/** An implementation of `Engine` that only uses standalone Scala code.
 *
 *  It natively supports atomic groups and possessive quantifiers, which are
 *  not part of the spec of `js.RegExp`. They can be understood as if the
 *  proposal [[https://github.com/tc39/proposal-regexp-atomic-operators]] had
 *  been added to the spec.
 */
private[regex] object WasmEngine extends Engine {
  type Dictionary[V] = HashMap[String, V]

  type RegExp = WasmRegExp
  type ExecResult = WasmExecResult
  type IndicesArray = Array[Int] // flattened pairs at (2*i, 2*i + 1)

  @inline
  def dictEmpty[V](): Dictionary[V] =
    new HashMap[String, V]()

  @inline
  def dictSet[V](dict: Dictionary[V], key: String, value: V): Unit =
    dict.put(key, value)

  @inline
  def dictContains[V](dict: Dictionary[V], key: String): Boolean =
    dict.containsKey(key)

  @inline
  def dictRawApply[V](dict: Dictionary[V], key: String): V =
    dict.get(key)

  @inline
  def dictGetOrElse[V](dict: Dictionary[V], key: String)(default: Supplier[V]): V = {
    val result = dict.get(key)
    if (result != null) result
    else default.get()
  }

  @inline
  def dictGetOrElseUpdate[V](dict: Dictionary[V], key: String)(default: Supplier[V]): V =
    dict.computeIfAbsent(key, _ => default.get())

  @inline
  def featureTest(flags: String): Boolean = true

  @inline
  def minimalFlags(): String = "us"

  def compile(pattern: String, flags: String): RegExp = {
    @inline def hasFlag(flag: Char): Boolean = flags.indexOf(flag) >= 0

    if (!hasFlag('u') || !hasFlag('s'))
      throw new AssertionError(s"Illegal flags: $flags")

    val unicodeIgnoreCase = hasFlag('i')
    val global = hasFlag('g')
    val sticky = hasFlag('y')

    val parser = new Parser(pattern, unicodeIgnoreCase)
    val root = parser.parseTopLevel()
    val groupNodeMap = parser.groupNodeMap.toArray(new Array[Matcher](parser.groupNodeMap.size()))
    new WasmRegExp(root, groupNodeMap, global, sticky)
  }

  @inline
  def createCanonicalScriptNameCache(): Dictionary[String] = null

  @inline
  def validateAndCanonicalizeScriptName(scriptName: String, cache: Dictionary[String]): String = {
    val scriptID = UnicodeData.scriptIDForName(scriptName)
    if (scriptID < 0)
      null
    else
      scriptID.toString()
  }

  @inline
  def validateScriptName(scriptName: String): Boolean =
    UnicodeData.scriptIDForName(scriptName) >= 0

  @inline
  def getLastIndex(regexp: RegExp): Int =
    regexp.lastIndex

  @inline
  def setLastIndex(regexp: RegExp, newLastIndex: Int): Unit =
    regexp.lastIndex = newLastIndex

  @inline
  def exec(regexp: RegExp, input: String): ExecResult =
    regexp.exec(input)

  @inline
  def test(regexp: RegExp, input: String): Boolean = {
    // https://tc39.es/ecma262/multipage/text-processing.html#sec-regexp.prototype.test
    exec(regexp, input) != null
  }

  @noinline
  def replaceAll(regexp: RegExp, input: String, replacer: Function[String, String]): String = {
    regexp.lastIndex = 0

    @inline @tailrec
    def loop(acc: String): String = {
      val start = regexp.lastIndex
      val mtch = exec(regexp, input)
      if (mtch == null)
        acc + input.substring(start)
      else
        loop(acc + input.substring(start, mtch.indices(0)) + replacer(mtch.getGroup(0)))
    }

    loop("")
  }

  @inline
  def getIndex(result: ExecResult): Int =
    result.index

  @inline
  def getInput(result: ExecResult): String =
    result.input

  @inline
  def getIndices(result: ExecResult): IndicesArray =
    result.indices

  @inline
  def setIndices(result: ExecResult, indices: IndicesArray): Unit =
    ()

  @inline
  def hasGroupMatch(result: ExecResult, group: Int): Boolean =
    getStart(result.indices, group) >= 0

  @inline
  def getGroup(result: ExecResult, group: Int): String =
    result.getGroup(group)

  @inline
  def getStart(indices: IndicesArray, group: Int): Int =
    indices(2 * group)

  @inline
  def getEnd(indices: IndicesArray, group: Int): Int =
    indices(2 * group + 1)

  /** Corresponds to a `js.RegExp.ExecResult`. */
  final class WasmExecResult(val input: String, val indices: IndicesArray) {
    val index = indices(0)

    def getGroup(group: Int): String = {
      val start = indices(group * 2)
      if (start < 0) null
      else input.substring(start, indices(group * 2 + 1))
    }
  }

  /** Immutable list of `CaptureRange` pairs.
   *
   *  The pairs are flattened in a single array of ints.
   *
   *  @see [[https://262.ecma-international.org/#pattern-capturerange]]
   */
  private final class Captures(ranges: Array[Int]) {
    def this(capturesSize: Int, size: Int) = {
      this(new Array[Int](size))
      Arrays.fill(ranges, 0, capturesSize, -1)
    }

    def toIndicesArray: IndicesArray = ranges.clone()

    @inline
    def get(group: Int): (Int, Int) =
      (ranges(group * 2), ranges(group * 2 + 1))

    /** Returns a copy of this `Captures` list with a new value for the given range. */
    def set(group: Int, start: Int, end: Int): Captures = {
      val newRanges = ranges.clone()
      newRanges(group * 2) = start
      newRanges(group * 2 + 1) = end
      new Captures(newRanges)
    }

    @inline
    def getState(index: Int): Int =
      ranges(index)

    def setState(index: Int, value: Int): Captures = {
      val newRanges = ranges.clone()
      newRanges(index) = value
      new Captures(newRanges)
    }

    /** Returns a copy of this `Captures` list where a range of ranges was erased.
     *
     *  This method erases the ranges at indices `parenIndex + 1` to
     *  `parenIndex + parenCount` (inclusive).
     */
    def erase(parenIndex: Int, parenCount: Int): Captures = {
      val newRanges = ranges.clone()
      for (group <- (parenIndex + 1) to (parenIndex + parenCount)) {
        newRanges(group * 2) = -1
        newRanges(group * 2 + 1) = -1
      }
      new Captures(newRanges)
    }

    def truncate(length: Int): Captures =
      if (ranges.length == length) this
      else new Captures(java.util.Arrays.copyOf(ranges, length))
  }

  /** Corresponds to a `js.RegExp`. */
  final class WasmRegExp(root: Matcher, groupNodeMap: Array[Matcher],
      global: Boolean, sticky: Boolean) {

    val capturingGroupsCount = groupNodeMap.length - 1

    private val capturesLength = 2 * (1 + capturingGroupsCount)
    private val totalStateLength = assignStateIndices(root, capturesLength)

    private val program: Program = {
      val buffer = new ArrayList[Int]()
      val stringsBuf = new ArrayList[String]()
      val codePointSetsBuf = new ArrayList[CodePointSet]()

      root.codegen(buffer, stringsBuf, codePointSetsBuf)
      buffer.add(KindMatch)

      val instructions = new Array[Int](buffer.size())
      for (i <- 0 until buffer.size())
        instructions(i) = buffer.get(i)
      val strings =
        if (stringsBuf.isEmpty()) null
        else stringsBuf.toArray(new Array[String](stringsBuf.size()))
      val codePointSets =
        if (codePointSetsBuf.isEmpty()) null
        else codePointSetsBuf.toArray(new Array[CodePointSet](codePointSetsBuf.size()))

      // System.out.println(Arrays.toString(instructions))
      // System.out.println(Arrays.toString(strings.asInstanceOf[Array[AnyRef]]))
      // System.out.println(Arrays.toString(codePointSets.asInstanceOf[Array[AnyRef]]))

      new Program(instructions, strings, codePointSets)
    }

    var lastIndex: Int = 0

    def exec(input: String): WasmExecResult = {
      // https://tc39.es/ecma262/multipage/text-processing.html#sec-regexpbuiltinexec

      // Step 1
      val length = input.length()

      // Step 2
      var lastIndex = this.lastIndex

      // Step 7: If global is false and sticky is false, set lastIndex to 0.
      if (!global && !sticky)
        lastIndex = 0

      // Step 13
      @inline @tailrec
      def loop(): MatchState = {
        if (lastIndex > length) {
          if (global || sticky)
            lastIndex = 0
          null
        } else {
          // val initState = new MatchState(input, lastIndex, new Captures(capturesLength))
          // val r = root(initState, y => y)
          // val r = coreAlgorithm(root, input, lastIndex, new Captures(capturesLength, totalStateLength))
          val r = coreAlgorithm(
              program, input, lastIndex, new Captures(capturesLength, totalStateLength), 0)

          r match {
            case Failure =>
              if (sticky) {
                lastIndex = 0
                null
              } else {
                lastIndex =
                  if (lastIndex == input.length()) lastIndex + 1
                  else input.offsetByCodePoints(lastIndex, 1)
                loop()
              }

            case r: MatchState =>
              r
          }
        }
      }

      val r = loop()

      if (r == null) {
        null
      } else {
        // Step 14
        val e = r.endIndex

        // Step 16
        if (global || sticky)
          this.lastIndex = e

        val groups = new Array[String](groupNodeMap.length)
        val captures = r.captures.truncate(capturesLength).set(0, lastIndex, e)
        new WasmExecResult(input, captures.toIndicesArray)
      }
    }
  }

  /** A `MatchResult` is either a [[MatchState]] or the special token
   *  [[Failure]] that indicates that the match failed.
   *
   *  @see [[https://262.ecma-international.org/15.0/index.html#pattern-matchresult]]
   */
  private sealed abstract class MatchResult

  /** Partial match state in the regular expression algorithms.
   *
   *  - `input` is the String being matched.
   *  - `endIndex` is a non-negative integer, corresponding to a `Char` offset
   *    into `input`, which is after the last input code point matched so far
   *    by the pattern.
   *  - `captures` holds the result of capturing parentheses.
   *
   *  The nth element of `captures` is either a CaptureRange representing the
   *  range of characters captured by the nth set of capturing parentheses, or
   *  undefined if the nth set of capturing parentheses hasn't been reached yet.
   *  In our implementation, `undefined` is represented as the pair `(-1, -1)`.
   *
   *  Due to backtracking, many `MatchState`s may be in use at any time during
   *  the matching process.
   *
   *  @see [[https://262.ecma-international.org/15.0/index.html#pattern-matchstate]]
   */
  private final class MatchState(val input: String, val endIndex: Int, val captures: Captures)
      extends MatchResult

  private object MatchState {
    def apply(input: String, endIndex: Int, captures: Captures): MatchState =
      new MatchState(input, endIndex, captures)
  }

  private object Failure extends MatchResult

  /** Does there exist a code point `x` in `cp`'s fold loop, other than `cp`, such that `f(x)`? */
  @inline
  private def existsInSimpleFoldLoopOf(cp: Int, f: IntPredicate): Boolean = {
    // scalastyle:off return
    var next = simpleCaseFoldLoop(cp)
    while (next != cp) {
      if (f.test(next))
        return true
      next = simpleCaseFoldLoop(next)
    }
    false
    // scalastyle:on return
  }

  private final class ContinuationCons(
      val node: Matcher,
      val next: ContinuationCons // nullable
  )

  @inline
  private def cons(head: Matcher, tail: ContinuationCons): ContinuationCons =
    new ContinuationCons(head, tail)

  private final class Configuration(
      val index: Int,
      val captures: Captures,
      val continuations: ContinuationCons // nullable
  )

  private val FailedConfiguration = new Configuration(-1, null, null)

  private final class Configuration2(
      val index: Int,
      val captures: Captures,
      val pc: Int
  )

  private val FailedConfiguration2 = new Configuration2(-1, null, -1)

  @inline
  private def indexPlusOneCodePoint(input: String, index: Int): Int = {
    if (Character.isHighSurrogate(input.charAt(index)) && // unlikely
        index < input.length() - 1 && Character.isLowSurrogate(input.charAt(index + 1))) {
      index + 2
    } else {
      index + 1
    }
  }

  @inline
  private def indexMinusOneCodePoint(input: String, index: Int): Int = {
    if (Character.isLowSurrogate(input.charAt(index - 1)) && // unlikely
        index > 1 && Character.isHighSurrogate(input.charAt(index - 2))) {
      index - 2
    } else {
      index - 1
    }
  }

  private def coreAlgorithm(root: Matcher, input: String, startIndex: Int,
      startCaptures: Captures): MatchResult = {
    // https://algorithm.tamnd.com/backtracking-regex-matching/

    // scalastyle:off return

    val inputLen = input.length()

    val K = new java.util.ArrayList[Configuration](4)
    K.add(FailedConfiguration)

    @inline def push(index: Int, captures: Captures, conts: ContinuationCons): Unit =
      K.add(new Configuration(index, captures, conts))

    @inline @tailrec
    def loop(index: Int, captures: Captures, conts: ContinuationCons): MatchResult = {
      if (conts == null)
        return (if (index >= 0) new MatchState(input, index, captures) else Failure)

      val matcher = conts.node
      val kTail = conts.next

      val matcher0 = matcher

      (matcher.kind: @switch) match {
        case KindLiteralMatcher =>
          val matcher = matcher0.asInstanceOf[LiteralMatcher]
          val literal = matcher.literal
          val endIndex = index + literal.length()
          if (input.startsWith(literal, index) && isCodePointBoundary(input, endIndex)) {
            loop(endIndex, captures, kTail)
          } else {
            val config = K.removeLastInternal()
            loop(config.index, config.captures, config.continuations)
          }

        case KindBackwardLiteralMatcher =>
          val matcher = matcher0.asInstanceOf[BackwardLiteralMatcher]
          val literal = matcher.literal
          val endIndex = index - literal.length()
          if (input.startsWith(literal, endIndex) && isCodePointBoundary(input, endIndex)) {
            loop(endIndex, captures, kTail)
          } else {
            val config = K.removeLastInternal()
            loop(config.index, config.captures, config.continuations)
          }

        case KindMatchAlternatives =>
          val matcher = matcher0.asInstanceOf[MatchAlternatives]
          push(index, captures, cons(matcher.m2, kTail))
          loop(index, captures, cons(matcher.m1, kTail))

        case KindMatchSequence =>
          val matcher = matcher0.asInstanceOf[MatchSequence]
          loop(index, captures, cons(matcher.m1, cons(matcher.m2, kTail)))

        case KindRepeatMatcher =>
          val matcher = matcher0.asInstanceOf[RepeatMatcher]
          // https://262.ecma-international.org/15.0/index.html#sec-runtime-semantics-repeatmatcher-abstract-operation
          import RepeatMatcher.MaxInfinity

          val progressStateIndex = matcher.progressStateIndex
          val counterStateIndex = matcher.counterStateIndex

          val counter = if (counterStateIndex < 0) 0 else captures.getState(counterStateIndex)

          /* if (index == checkIndex) {
            val config = K.removeLastInternal()
            loop(config.index, config.captures, config.continuations)
          } else */
          if (counter == matcher.max) {
            // Like EmptyMatcher
            loop(index, captures, kTail)
          } else {
            val m = matcher.m
            val parenCount = matcher.parenCount

            var newCaptures =
              if (parenCount == 0) captures // fast path; avoids allocating a new Captures
              else captures.erase(matcher.parenIndex, parenCount)
            if (counterStateIndex >= 0)
              newCaptures = newCaptures.setState(counterStateIndex, counter + 1)
            if (progressStateIndex >= 0)
              newCaptures = newCaptures.setState(progressStateIndex, index)

            if (counter < matcher.min) {
              loop(index, newCaptures, cons(m, conts))
            } else {
              val nextTail =
                if (progressStateIndex < 0) cons(m, conts)
                else cons(m, cons(matcher.checkMatcher, conts))

              if (matcher.greedy) {
                push(index, captures, kTail)
                loop(index, newCaptures, nextTail)
              } else {
                push(index, newCaptures, nextTail)
                loop(index, captures, kTail)
              }
            }
          }

        case KindCheckMatcher =>
          val matcher = matcher0.asInstanceOf[CheckMatcher]
          if (index != captures.getState(matcher.stateIndex)) {
            loop(index, captures, kTail)
          } else {
            val config = K.removeLastInternal()
            loop(config.index, config.captures, config.continuations)
          }

        case KindAtomicMatcher =>
          val matcher = matcher0.asInstanceOf[AtomicMatcher]
          coreAlgorithm(matcher.m, input, index, captures) match {
            case success: MatchState =>
              loop(success.endIndex, success.captures, kTail)
            case Failure =>
              val config = K.removeLastInternal()
              loop(config.index, config.captures, config.continuations)
          }

        case KindCaretAssertion =>
          if (index == 0) {
            loop(index, captures, kTail)
          } else {
            val config = K.removeLastInternal()
            loop(config.index, config.captures, config.continuations)
          }

        case KindDollarAssertion =>
          if (index == inputLen) {
            loop(index, captures, kTail)
          } else {
            val config = K.removeLastInternal()
            loop(config.index, config.captures, config.continuations)
          }

        case KindWordBoundaryAssertion =>
          val matcher = matcher0.asInstanceOf[WordBoundaryAssertion]
          import WordBoundaryAssertion._
          val a = isWordChar(input, index - 1)
          val b = isWordChar(input, index)
          val isBoundary = a != b
          if (isBoundary != matcher.negated) {
            loop(index, captures, kTail)
          } else {
            val config = K.removeLastInternal()
            loop(config.index, config.captures, config.continuations)
          }

        case KindBackReferenceMatcher =>
          val matcher = matcher0.asInstanceOf[BackReferenceMatcher]
          // https://262.ecma-international.org/15.0/index.html#sec-backreference-matcher
          val ref = captures.get(matcher.groupNumber)
          if (ref._1 < 0) {
            // That group was not matched; match an empty string
            loop(index, captures, kTail)
          } else {
            val refStart = ref._1
            val refLen = ref._2 - refStart

            val forward = matcher.forward
            val endIndex = if (forward) index + refLen else index - refLen
            val lookAt = if (forward) index else endIndex

            // regionMatches returns false on out-of-bounds
            if (input.regionMatches(matcher.unicodeIgnoreCase, lookAt, input, refStart, refLen)) {
              loop(endIndex, captures, kTail)
            } else {
              val config = K.removeLastInternal()
              loop(config.index, config.captures, config.continuations)
            }
          }

        case KindPositiveLookAroundMatcher =>
          val matcher = matcher0.asInstanceOf[PositiveLookAroundMatcher]
          coreAlgorithm(matcher.m, input, index, captures) match {
            case success: MatchState =>
              loop(index, success.captures, kTail)
            case Failure =>
              val config = K.removeLastInternal()
              loop(config.index, config.captures, config.continuations)
          }

        case KindNegativeLookAroundMatcher =>
          val matcher = matcher0.asInstanceOf[NegativeLookAroundMatcher]
          coreAlgorithm(matcher.m, input, index, captures) match {
            case success: MatchState =>
              val config = K.removeLastInternal()
              loop(config.index, config.captures, config.continuations)
            case Failure =>
              loop(index, captures, kTail)
          }

        case KindForwardDotMatcher =>
          if (index < inputLen) {
            loop(indexPlusOneCodePoint(input, index), captures, kTail)
          } else {
            val config = K.removeLastInternal()
            loop(config.index, config.captures, config.continuations)
          }

        case KindBackwardDotMatcher =>
          if (index > 0) {
            loop(indexMinusOneCodePoint(input, index), captures, kTail)
          } else {
            val config = K.removeLastInternal()
            loop(config.index, config.captures, config.continuations)
          }

        case KindForwardCharacterSetMatcher =>
          val matcher = matcher0.asInstanceOf[ForwardCharacterSetMatcher]
          // https://262.ecma-international.org/15.0/index.html#sec-compileatom
          if (index < inputLen) {
            val cp = input.codePointAt(index)
            val found = {
              matcher.set.contains(cp) ||
              (matcher.unicodeIgnoreCase && existsInSimpleFoldLoopOf(cp, matcher.set.contains(_)))
            }
            if (found != matcher.invert) {
              loop(index + Character.charCount(cp), captures, kTail)
            } else {
              val config = K.removeLastInternal()
              loop(config.index, config.captures, config.continuations)
            }
          } else {
            val config = K.removeLastInternal()
            loop(config.index, config.captures, config.continuations)
          }

        case KindBackwardCharacterSetMatcher =>
          val matcher = matcher0.asInstanceOf[BackwardCharacterSetMatcher]
          // https://262.ecma-international.org/15.0/index.html#sec-compileatom
          if (index > 0) {
            val cp = input.codePointBefore(index)
            val found = {
              matcher.set.contains(cp) ||
              (matcher.unicodeIgnoreCase && existsInSimpleFoldLoopOf(cp, matcher.set.contains(_)))
            }
            if (found != matcher.invert) {
              loop(index - Character.charCount(cp), captures, kTail)
            } else {
              val config = K.removeLastInternal()
              loop(config.index, config.captures, config.continuations)
            }
          } else {
            val config = K.removeLastInternal()
            loop(config.index, config.captures, config.continuations)
          }

        case KindCapturingGroupMatcher =>
          val matcher = matcher0.asInstanceOf[CapturingGroupMatcher]
          val recordCaptureMatcher = new RecordCaptureMatcher(index, matcher.number)
          loop(index, captures, cons(matcher.m, cons(recordCaptureMatcher, kTail)))

        case KindRecordCaptureMatcher =>
          val matcher = matcher0.asInstanceOf[RecordCaptureMatcher]
          val origIndex = matcher.origIndex
          val groupNumber = matcher.groupNumber
          val newCaptures =
            if (index >= origIndex) captures.set(groupNumber, origIndex, index)
            else captures.set(groupNumber, index, origIndex)
          loop(index, newCaptures, kTail)

        case KindNonCapturingGroupMatcher =>
          val matcher = matcher0.asInstanceOf[NonCapturingGroupMatcher]
          loop(index, captures, cons(matcher.m, kTail))

        case KindEmptyMatcher =>
          loop(index, captures, kTail)
      }
    }

    loop(startIndex, startCaptures, cons(root, null))

    // scalastyle:on return
  }

  private final class Program(
      val instructions: Array[Int],
      val strings: Array[String],
      val codePointSets: Array[CodePointSet]
  )

  private def coreAlgorithm(program0: Program, input: String, startIndex: Int,
      startCaptures: Captures, startPC: Int): MatchResult = {
    // https://algorithm.tamnd.com/backtracking-regex-matching/

    // scalastyle:off return

    val program = program0.instructions

    val inputLen = input.length()

    val K = new java.util.ArrayList[Configuration2](4)
    K.add(FailedConfiguration2)

    @inline def push(index: Int, captures: Captures, pc: Int): Unit =
      K.add(new Configuration2(index, captures, pc))

    @inline @tailrec
    def loop(index: Int, captures: Captures, pc: Int): MatchResult = {
      if (pc < 0)
        return Failure

      val instruction = program(pc)
      val opCode = instruction & 31

      @inline def opArg: Int =
        instruction >>> 5

      @inline def twoOpArgs: (Int, Int) =
        ((instruction >>> 5) & ((1 << 13) - 1), instruction >>> (5 + 13))

      (opCode: @switch) match {
        case KindLiteralMatcher =>
          val literal = program0.strings(opArg)
          val endIndex = index + literal.length()
          if (input.startsWith(literal, index) && isCodePointBoundary(input, endIndex)) {
            loop(endIndex, captures, pc + 1)
          } else {
            val config = K.removeLastInternal()
            loop(config.index, config.captures, config.pc)
          }

        case KindBackwardLiteralMatcher =>
          val literal = program0.strings(opArg)
          val endIndex = index - literal.length()
          if (input.startsWith(literal, endIndex) && isCodePointBoundary(input, endIndex)) {
            loop(endIndex, captures, pc + 1)
          } else {
            val config = K.removeLastInternal()
            loop(config.index, config.captures, config.pc)
          }

        case KindSplit =>
          push(index, captures, opArg)
          loop(index, captures, pc + 1)

        case KindSplitReverse =>
          push(index, captures, pc + 1)
          loop(index, captures, opArg)

        case KindSaveIndex =>
          val newCaptures = captures.setState(opArg, index)
          loop(index, newCaptures, pc + 1)

        case KindSetZero =>
          val newCaptures = captures.setState(opArg, 0)
          loop(index, newCaptures, pc + 1)

        case KindErase =>
          val (startIndex, count) = twoOpArgs
          loop(index, captures.erase(startIndex, count), pc + 1)

        case KindJump =>
          loop(index, captures, opArg)

        case KindIncAndJumpIfLt =>
          val (stateIndex, targetPC) = twoOpArgs
          val testValue = program(pc + 1)
          val newValue = captures.getState(stateIndex) + 1
          val newCaptures = captures.setState(stateIndex, newValue)
          if (Integer.unsigned_<(newValue, testValue))
            loop(index, newCaptures, targetPC)
          else
            loop(index, newCaptures, pc + 2)

        case KindIncAndJumpIfGe =>
          val (stateIndex, targetPC) = twoOpArgs
          val testValue = program(pc + 1)
          val newValue = captures.getState(stateIndex) + 1
          val newCaptures = captures.setState(stateIndex, newValue)
          if (Integer.unsigned_>=(newValue, testValue))
            loop(index, newCaptures, targetPC)
          else
            loop(index, newCaptures, pc + 2)

        case KindLoopMinMaxChecks =>
          val counterIndex = opArg
          val counter = captures.getState(counterIndex) + 1
          val newCaptures = captures.setState(counterIndex, counter)

          val min = program(pc + 1)
          if (Integer.unsigned_<(counter, min)) {
            val targetPC = program(pc + 2)
            loop(index, newCaptures, targetPC)
          } else {
            val max = program(pc + 3)
            if (Integer.unsigned_>=(counter, max)) {
              val targetPC = program(pc + 4)
              loop(index, newCaptures, targetPC)
            } else {
              loop(index, newCaptures, pc + 5)
            }
          }

        case KindLoopMinMaxProgressChecks =>
          val (counterIndex, progressIndex) = twoOpArgs
          val counter = captures.getState(counterIndex) + 1
          val newCaptures = captures.setState(counterIndex, counter)

          val min = program(pc + 1)
          if (Integer.unsigned_<(counter, min)) {
            val targetPC = program(pc + 2)
            loop(index, newCaptures, targetPC)
          } else if (counter == min || index != newCaptures.getState(progressIndex)) {
            val max = program(pc + 3)
            if (Integer.unsigned_>=(counter, max)) {
              val targetPC = program(pc + 4)
              loop(index, newCaptures, targetPC)
            } else {
              loop(index, newCaptures, pc + 5)
            }
          } else {
            val config = K.removeLastInternal()
            loop(config.index, config.captures, config.pc)
          }

        /*case KindRepeatMatcher =>
          val matcher = matcher0.asInstanceOf[RepeatMatcher]
          // https://262.ecma-international.org/15.0/index.html#sec-runtime-semantics-repeatmatcher-abstract-operation
          import RepeatMatcher.MaxInfinity

          val progressStateIndex = matcher.progressStateIndex
          val counterStateIndex = matcher.counterStateIndex

          val counter = if (counterStateIndex < 0) 0 else captures.getState(counterStateIndex)

          /* if (index == checkIndex) {
            val config = K.removeLastInternal()
            loop(config.index, config.captures, config.continuations)
          } else */
          if (counter == matcher.max) {
            // Like EmptyMatcher
            loop(index, captures, kTail)
          } else {
            val m = matcher.m
            val parenCount = matcher.parenCount

            var newCaptures =
              if (parenCount == 0) captures // fast path; avoids allocating a new Captures
              else captures.erase(matcher.parenIndex, parenCount)
            if (counterStateIndex >= 0)
              newCaptures = newCaptures.setState(counterStateIndex, counter + 1)
            if (progressStateIndex >= 0)
              newCaptures = newCaptures.setState(progressStateIndex, index)

            if (counter < matcher.min) {
              loop(index, newCaptures, cons(m, conts))
            } else {
              val nextTail =
                if (progressStateIndex < 0) cons(m, conts)
                else cons(m, cons(matcher.checkMatcher, conts))

              if (matcher.greedy) {
                push(index, captures, kTail)
                loop(index, newCaptures, nextTail)
              } else {
                push(index, newCaptures, nextTail)
                loop(index, captures, kTail)
              }
            }
          }*/

        case KindCheckMatcher =>
          if (index != captures.getState(opArg)) {
            loop(index, captures, pc + 1)
          } else {
            val config = K.removeLastInternal()
            loop(config.index, config.captures, config.pc)
          }

        case KindAtomicMatcher =>
          coreAlgorithm(program0, input, index, captures, pc + 1) match {
            case success: MatchState =>
              loop(success.endIndex, success.captures, opArg)
            case Failure =>
              val config = K.removeLastInternal()
              loop(config.index, config.captures, config.pc)
          }

        case KindCaretAssertion =>
          if (index == 0) {
            loop(index, captures, pc + 1)
          } else {
            val config = K.removeLastInternal()
            loop(config.index, config.captures, config.pc)
          }

        case KindDollarAssertion =>
          if (index == inputLen) {
            loop(index, captures, pc + 1)
          } else {
            val config = K.removeLastInternal()
            loop(config.index, config.captures, config.pc)
          }

        case KindWordBoundaryAssertion =>
          import WordBoundaryAssertion._
          val a = isWordChar(input, index - 1)
          val b = isWordChar(input, index)
          val isBoundary = a != b
          val negated = opArg != 0
          if (isBoundary != negated) {
            loop(index, captures, pc + 1)
          } else {
            val config = K.removeLastInternal()
            loop(config.index, config.captures, config.pc)
          }

        case KindBackReferenceMatcher =>
          val arg = opArg
          val groupNumber = arg >>> 2
          val ref = captures.get(groupNumber)
          if (ref._1 < 0) {
            // That group was not matched; match an empty string
            loop(index, captures, pc + 1)
          } else {
            val refStart = ref._1
            val refLen = ref._2 - refStart

            val forward = (arg & 1) != 0
            val unicodeIgnoreCase = (arg & 2) != 0

            val endIndex = if (forward) index + refLen else index - refLen
            val lookAt = if (forward) index else endIndex

            // regionMatches returns false on out-of-bounds
            if (input.regionMatches(unicodeIgnoreCase, lookAt, input, refStart, refLen)) {
              loop(endIndex, captures, pc + 1)
            } else {
              val config = K.removeLastInternal()
              loop(config.index, config.captures, config.pc)
            }
          }

        case KindPositiveLookAroundMatcher =>
          coreAlgorithm(program0, input, index, captures, pc + 1) match {
            case success: MatchState =>
              loop(index, success.captures, opArg)
            case Failure =>
              val config = K.removeLastInternal()
              loop(config.index, config.captures, config.pc)
          }

        case KindNegativeLookAroundMatcher =>
          coreAlgorithm(program0, input, index, captures, pc + 1) match {
            case success: MatchState =>
              val config = K.removeLastInternal()
              loop(config.index, config.captures, config.pc)
            case Failure =>
              loop(index, captures, opArg)
          }

        case KindForwardDotMatcher =>
          if (index < inputLen) {
            loop(indexPlusOneCodePoint(input, index), captures, pc + 1)
          } else {
            val config = K.removeLastInternal()
            loop(config.index, config.captures, config.pc)
          }

        case KindBackwardDotMatcher =>
          if (index > 0) {
            loop(indexMinusOneCodePoint(input, index), captures, pc + 1)
          } else {
            val config = K.removeLastInternal()
            loop(config.index, config.captures, config.pc)
          }

        case KindForwardCharacterSetMatcher =>
          // https://262.ecma-international.org/15.0/index.html#sec-compileatom

          if (index < inputLen) {
            val arg = opArg
            val invert = (arg & 1) != 0
            val unicodeIgnoreCase = (arg & 2) != 0
            val set = program0.codePointSets(arg >>> 2)

            val cp = input.codePointAt(index)
            val found = {
              set.contains(cp) ||
              (unicodeIgnoreCase && existsInSimpleFoldLoopOf(cp, set.contains(_)))
            }
            if (found != invert) {
              loop(index + Character.charCount(cp), captures, pc + 1)
            } else {
              val config = K.removeLastInternal()
              loop(config.index, config.captures, config.pc)
            }
          } else {
            val config = K.removeLastInternal()
            loop(config.index, config.captures, config.pc)
          }

        case KindBackwardCharacterSetMatcher =>
          // https://262.ecma-international.org/15.0/index.html#sec-compileatom

          if (index > 0) {
            val arg = opArg
            val invert = (arg & 1) != 0
            val unicodeIgnoreCase = (arg & 2) != 0
            val set = program0.codePointSets(arg >>> 2)

            val cp = input.codePointBefore(index)
            val found = {
              set.contains(cp) ||
              (unicodeIgnoreCase && existsInSimpleFoldLoopOf(cp, set.contains(_)))
            }
            if (found != invert) {
              loop(index - Character.charCount(cp), captures, pc + 1)
            } else {
              val config = K.removeLastInternal()
              loop(config.index, config.captures, config.pc)
            }
          } else {
            val config = K.removeLastInternal()
            loop(config.index, config.captures, config.pc)
          }

        case KindMatch =>
          MatchState(input, index, captures)
      }
    }

    loop(startIndex, startCaptures, startPC)

    // scalastyle:on return
  }

  /** A `MatcherContinuation`` is an *Abstract Closure* that takes one
   *  [[MatchState]] argument and returns a [[MatchResult]] result.
   *
   *  The `MatcherContinuation` attempts to match the remaining portion
   *  (specified by the closure's captured values) of the pattern against
   *  `x.input`, starting at the intermediate state given by its `MatchState`
   *  argument.
   *
   *  If the match succeeds, the `MatcherContinuation` returns the final
   *  `MatchState` that it reached; if the match fails, it returns `Failure`.
   *
   *  This interface is intended to be used as a SAM type.
   *
   *  @see [[https://262.ecma-international.org/15.0/index.html#pattern-matchercontinuation]]
   */
  @FunctionalInterface
  private trait MatchContinuation {
    def apply(x: MatchState): MatchResult
  }

  /** A regular expression node, which embeds the matching logic.
   *
   *  A `Matcher` is an *Abstract Closure* that takes a [[MatchState]] and a
   *  [[MatcherContinuation]] and returns a [[MatchResult]] result.
   *
   *  A `Matcher` attempts to match a middle subpattern (specified by the
   *  closure's captured values) of the pattern against the `MatchState`'s
   *  `input`, starting at the intermediate state given by its `MatchState`
   *  argument. The `MatcherContinuation` argument should be a closure that
   *  matches the rest of the pattern. After matching the subpattern of a
   *  pattern to obtain a new `MatchState`, the `Matcher` then calls
   *  `MatcherContinuation` on that new `MatchState` to test if the rest of the
   *  pattern can match as well. If it can, the `Matcher` returns the
   *  `MatchState` returned by `MatcherContinuation`; if not, the `Matcher` may
   *  try different choices at its choice points, repeatedly calling
   *  `MatcherContinuation` until it either succeeds or all possibilities have
   *  been exhausted.
   *
   *  @see [[https://262.ecma-international.org/15.0/index.html#pattern-matcher]]
   */
  private sealed abstract class Matcher(val kind: Int) {
    def definitelyNotEmpty: Boolean

    def apply(x: MatchState, c: MatchContinuation): MatchResult

    def codegen(buffer: ArrayList[Int], strings: ArrayList[String],
        codePointSets: ArrayList[CodePointSet]): Unit
  }

  private def assignStateIndices(matcher: Matcher, lastIndex: Int): Int = matcher match {
    case matcher: RepeatMatcher =>
      var last = lastIndex
      if (matcher.min != 0 || matcher.max != RepeatMatcher.MaxInfinity) {
        matcher.counterStateIndex = last
        last += 1
      }
      if (!matcher.iterationDefinitelyNotEmpty && matcher.min != matcher.max) {
        matcher.progressStateIndex = last
        last += 1
      }
      assignStateIndices(matcher.m, last)

    case matcher: AtomicMatcher =>
      assignStateIndices(matcher.m, lastIndex)
    case matcher: MatchAlternatives =>
      assignStateIndices(matcher.m2, assignStateIndices(matcher.m1, lastIndex))
    case matcher: MatchSequence =>
      assignStateIndices(matcher.m2, assignStateIndices(matcher.m1, lastIndex))
    case matcher: PositiveLookAroundMatcher =>
      assignStateIndices(matcher.m, lastIndex)
    case matcher: NegativeLookAroundMatcher =>
      assignStateIndices(matcher.m, lastIndex)
    case matcher: CapturingGroupMatcher =>
      assignStateIndices(matcher.m, lastIndex)
    case matcher: NonCapturingGroupMatcher =>
      assignStateIndices(matcher.m, lastIndex)

    case _:CheckMatcher | EmptyMatcher | CaretAssertion | DollarAssertion |
        _:WordBoundaryAssertion | _:AnyLiteralMatcher | ForwardDotMatcher |
        BackwardDotMatcher | _:ForwardCharacterSetMatcher |
        _:BackwardCharacterSetMatcher | _:RecordCaptureMatcher |
        _:BackReferenceMatcher =>
      lastIndex
  }

  private final val KindLiteralMatcher = 0
  private final val KindBackwardLiteralMatcher = 1
  private final val KindMatchAlternatives = 2
  private final val KindMatchSequence = 3
  private final val KindRepeatMatcher = 4
  private final val KindCheckMatcher = 5
  private final val KindAtomicMatcher = 6
  private final val KindCaretAssertion = 7
  private final val KindDollarAssertion = 8
  private final val KindWordBoundaryAssertion = 9
  private final val KindBackReferenceMatcher = 10
  private final val KindPositiveLookAroundMatcher = 11
  private final val KindNegativeLookAroundMatcher = 12
  private final val KindForwardDotMatcher = 13
  private final val KindBackwardDotMatcher = 14
  private final val KindForwardCharacterSetMatcher = 15
  private final val KindBackwardCharacterSetMatcher = 16
  private final val KindCapturingGroupMatcher = 17
  private final val KindRecordCaptureMatcher = 18
  private final val KindNonCapturingGroupMatcher = 19
  private final val KindEmptyMatcher = 20

  private final val KindSplit = 21
  private final val KindSplitReverse = 22
  private final val KindSaveIndex = 23
  private final val KindSetZero = 24
  private final val KindErase = 25
  private final val KindJump = 26
  private final val KindIncAndJumpIfLt = 27
  private final val KindIncAndJumpIfGe = 28
  private final val KindLoopMinMaxChecks = 29
  private final val KindLoopMinMaxProgressChecks = 30
  private final val KindMatch = 31

  @inline private def makeWithArg(op: Int, arg: Int): Int =
    op | (arg << 5)

  @inline private def makeWithArg(op: Int, arg: Boolean): Int =
    makeWithArg(op, boolToInt(arg))

  @inline private def makeWithArgs(op: Int, arg1: Int, arg2: Int): Int =
    op | (arg1 << 5) | (arg2 << (5 + 13))

  /** Repeat matcher.
   *
   *  @see [[https://262.ecma-international.org/15.0/index.html#sec-runtime-semantics-repeatmatcher-abstract-operation]]
   */
  private final class RepeatMatcher(val m: Matcher, val min: Int, val max: Int,
      val greedy: Boolean, val parenIndex: Int, val parenCount: Int, val checkIndex: Int)
      extends Matcher(KindRepeatMatcher) {

    import RepeatMatcher._

    val iterationDefinitelyNotEmpty = m.definitelyNotEmpty

    var counterStateIndex: Int = -1
    var progressStateIndex: Int = -1

    lazy val checkMatcher: CheckMatcher =
      if (iterationDefinitelyNotEmpty) null
      else new CheckMatcher(progressStateIndex)

    def definitelyNotEmpty: Boolean = min != 0 && iterationDefinitelyNotEmpty

    def apply(x: MatchState, c: MatchContinuation): MatchResult =
      loop(min, max, x, c)

    private def loop(min: Int, max: Int, x: MatchState, c: MatchContinuation): MatchResult = {
      if (max == 0) {
        c(x)
      } else {
        val d: MatchContinuation = { y =>
          if (min == 0 && y.endIndex == x.endIndex) {
            Failure
          } else {
            val min2 = if (min == 0) 0 else min - 1
            val max2 = if (max == MaxInfinity) MaxInfinity else max - 1
            loop(min2, max2, y, c)
          }
        }

        val xr =
          if (parenCount == 0) x
          else MatchState(x.input, x.endIndex, x.captures.erase(parenIndex, parenCount))

        if (min != 0) {
          m(xr, d)
        } else if (!greedy) {
          c(x) match {
            case z: MatchState => z
            case Failure       => m(xr, d)
          }
        } else {
          m(xr, d) match {
            case z: MatchState => z
            case Failure       => c(x)
          }
        }
      }
    }

    def codegen(buffer: ArrayList[Int], strings: ArrayList[String],
        codePointSets: ArrayList[CodePointSet]): Unit = {
      if (counterStateIndex >= 0)
        buffer.add(makeWithArg(KindSetZero, counterStateIndex))

      val startLabel = buffer.size()

      def emitErase(): Unit = {
        if (parenCount != 0)
          buffer.add(makeWithArgs(KindErase, parenIndex, parenCount))
      }

      if (progressStateIndex >= 0)
        buffer.add(makeWithArg(KindSaveIndex, progressStateIndex))

      if (min == max) {
        // Exact number of repetitions; we won't need splitting at all

        if (min <= 1) {
          // Just in case; this is pointless, but RepeatMatcher must deal with it
          if (min == 1)
            m.codegen(buffer, strings, codePointSets)
        } else {
          emitErase()
          m.codegen(buffer, strings, codePointSets)
          buffer.add(makeWithArgs(KindIncAndJumpIfLt, counterStateIndex, startLabel))
          buffer.add(min)
        }
      } else if (min == 1 && iterationDefinitelyNotEmpty) {
        // Common case for '+'

        emitErase()
        m.codegen(buffer, strings, codePointSets)

        if (max != MaxInfinity) {
          val endLabel = buffer.size() + 2 + 1
          buffer.add(makeWithArgs(KindIncAndJumpIfGe, counterStateIndex, endLabel))
          buffer.add(max)
        }

        if (greedy)
          buffer.add(makeWithArg(KindSplitReverse, startLabel))
        else
          buffer.add(makeWithArg(KindSplit, startLabel))
      } else if (min == 0) {
        // Common case for '*' and '?'; maybe a non-zero maximum bound

        val initSplitIndex = buffer.size()
        buffer.add(KindSplit) // we'll rewrite this later

        if (max != 1)
          emitErase()
        m.codegen(buffer, strings, codePointSets)

        if (progressStateIndex >= 0)
          buffer.add(makeWithArg(KindCheckMatcher, progressStateIndex))

        if (max == MaxInfinity) {
          buffer.add(makeWithArg(KindJump, startLabel))
        } else if (max > 1) {
          buffer.add(makeWithArgs(KindIncAndJumpIfLt, counterStateIndex, startLabel))
          buffer.add(max)
        }

        val endLabel = buffer.size()
        if (greedy)
          buffer.set(initSplitIndex, makeWithArg(KindSplit, endLabel))
        else
          buffer.set(initSplitIndex, makeWithArg(KindSplitReverse, endLabel))
      } else {
        emitErase()
        m.codegen(buffer, strings, codePointSets)

        val endLabel = buffer.size() + 5 + 1

        if (progressStateIndex < 0) {
          buffer.add(makeWithArg(KindLoopMinMaxChecks, counterStateIndex))
        } else {
          buffer.add(
              makeWithArgs(KindLoopMinMaxProgressChecks, counterStateIndex, progressStateIndex))
        }
        buffer.add(min)
        buffer.add(startLabel)
        buffer.add(max)
        buffer.add(endLabel)

        if (greedy)
          buffer.add(makeWithArg(KindSplitReverse, startLabel))
        else
          buffer.add(makeWithArg(KindSplit, startLabel))
      }
    }
  }

  private object RepeatMatcher {

    /** Used for the value of `RepeatMatcher.max` signaling that there is no maximum. */
    final val MaxInfinity = -1
  }

  private final class CheckMatcher(val stateIndex: Int) extends Matcher(KindCheckMatcher) {
    if (stateIndex < 0)
      throw new AssertionError("Trying to create a CheckMatcher with stateIndex negative")

    def definitelyNotEmpty: Boolean = false

    def apply(x: MatchState, c: MatchContinuation): MatchResult = null

    def codegen(buffer: ArrayList[Int], strings: ArrayList[String],
        codePointSets: ArrayList[CodePointSet]): Unit = ()
  }

  /** Matcher for an atomic group.
   *
   *  This is generated around greedy quantifier to implement the semantics of
   *  possessive quantifiers.
   */
  private final class AtomicMatcher(val m: Matcher) extends Matcher(KindAtomicMatcher) {
    def definitelyNotEmpty: Boolean = m.definitelyNotEmpty

    def apply(x: MatchState, c: MatchContinuation): MatchResult = {
      /* Inspired by the logic for (?=...) lookaheads.
       * The terminal continuation `y => y` prevents backtracking within `m`.
       */
      m(x, y => y) match {
        case r: MatchState => c(r)
        case Failure       => Failure
      }
    }

    def codegen(buffer: ArrayList[Int], strings: ArrayList[String],
        codePointSets: ArrayList[CodePointSet]): Unit = {
      val initInstrIndex = buffer.size()
      buffer.add(KindAtomicMatcher) // rewritten later

      m.codegen(buffer, strings, codePointSets)
      buffer.add(KindMatch)

      buffer.set(initInstrIndex, makeWithArg(KindAtomicMatcher, buffer.size()))
    }
  }

  private def makeRepeatMatcher(m: Matcher, min: Int, max: Int,
      greedy: Boolean, possessive: Boolean, parenIndex: Int, parenCount: Int): Matcher = {
    val repeatMatcher = new RepeatMatcher(m, min, max, greedy, parenIndex, parenCount, -1)
    if (possessive)
      new AtomicMatcher(repeatMatcher)
    else
      repeatMatcher
  }

  /** A forward literal matcher. */
  private object EmptyMatcher extends Matcher(KindEmptyMatcher) {
    def definitelyNotEmpty: Boolean = false

    def apply(x: MatchState, c: MatchContinuation): MatchResult = c(x)

    def codegen(buffer: ArrayList[Int], strings: ArrayList[String],
        codePointSets: ArrayList[CodePointSet]): Unit = ()
  }

  /** An alternatives node such as `ab|cd`.
   *
   *  Generalized to `n >= 0` alternatives from `MatchTwoAlternatives`.
   *  When `n == 0`, this matcher always fails.
   *
   *  @see [[https://262.ecma-international.org/15.0/index.html#sec-matchtwoalternatives]]
   */
  private final class MatchAlternatives(val m1: Matcher, val m2: Matcher)
      extends Matcher(KindMatchAlternatives) {
    def definitelyNotEmpty: Boolean = m1.definitelyNotEmpty && m2.definitelyNotEmpty

    def apply(x: MatchState, c: MatchContinuation): MatchResult = {
      m1(x, c) match {
        case r: MatchState =>
          r
        case Failure =>
          m2(x, c)
      }
    }

    def codegen(buffer: ArrayList[Int], strings: ArrayList[String],
        codePointSets: ArrayList[CodePointSet]): Unit = {
      val splitIndex = buffer.size()
      buffer.add(KindSplit) // rewritten later

      m1.codegen(buffer, strings, codePointSets)
      val jumpIndex = buffer.size()
      buffer.add(KindJump) // rewritten later

      buffer.set(splitIndex, makeWithArg(KindSplit, buffer.size()))

      m2.codegen(buffer, strings, codePointSets)

      buffer.set(jumpIndex, makeWithArg(KindJump, buffer.size()))
    }
  }

  private def makeAlternativesMatcher(alternatives: ArrayList[Matcher]): Matcher = {
    val size = alternatives.size()
    var result = alternatives.get(size - 1)
    var i = size - 2
    while (i >= 0) {
      result = new MatchAlternatives(alternatives.get(i), result)
      i -= 1
    }
    result
  }

  /** A sequence of consecutive nodes.
   *
   *  @see [[https://262.ecma-international.org/15.0/index.html#sec-matchsequence]]
   */
  private final class MatchSequence(val m1: Matcher, val m2: Matcher)
      extends Matcher(KindMatchSequence) {
    def definitelyNotEmpty: Boolean = m1.definitelyNotEmpty || m2.definitelyNotEmpty

    def apply(x: MatchState, c: MatchContinuation): MatchResult = {
      m1(x,
          { y =>
            m2(y, c)
          })
    }

    def codegen(buffer: ArrayList[Int], strings: ArrayList[String],
        codePointSets: ArrayList[CodePointSet]): Unit = {
      m1.codegen(buffer, strings, codePointSets)
      m2.codegen(buffer, strings, codePointSets)
    }
  }

  private def makeMatchSequence(sequence: ArrayList[Matcher], forward: Boolean): Matcher = {
    sequence.size() match {
      case 0 =>
        EmptyMatcher
      case 1 =>
        sequence.get(0)
      case size if forward =>
        val iter = sequence.listIterator(size)
        var result = iter.previous()
        while (iter.hasPrevious())
          result = new MatchSequence(iter.previous(), result)
        result
      case size =>
        val iter = sequence.listIterator()
        var result = iter.next()
        while (iter.hasNext())
          result = new MatchSequence(iter.next(), result)
        result
    }
  }

  /** `^` assertion.
   *
   *  @see [[https://262.ecma-international.org/15.0/index.html#sec-compileassertion]]
   */
  private object CaretAssertion extends Matcher(KindCaretAssertion) {
    def definitelyNotEmpty: Boolean = false

    def apply(x: MatchState, c: MatchContinuation): MatchResult = {
      if (x.endIndex == 0)
        c(x)
      else
        Failure
    }

    def codegen(buffer: ArrayList[Int], strings: ArrayList[String],
        codePointSets: ArrayList[CodePointSet]): Unit = {
      buffer.add(KindCaretAssertion)
    }
  }

  /** `$` assertion.
   *
   *  @see [[https://262.ecma-international.org/15.0/index.html#sec-compileassertion]]
   */
  private object DollarAssertion extends Matcher(KindDollarAssertion) {
    def definitelyNotEmpty: Boolean = false

    def apply(x: MatchState, c: MatchContinuation): MatchResult = {
      if (x.endIndex == x.input.length())
        c(x)
      else
        Failure
    }

    def codegen(buffer: ArrayList[Int], strings: ArrayList[String],
        codePointSets: ArrayList[CodePointSet]): Unit = {
      buffer.add(KindDollarAssertion)
    }
  }

  /** `\b` or `\B` assertion, assuming the 'i' flag was not used.
   *
   *  @see [[https://262.ecma-international.org/15.0/index.html#sec-compileassertion]]
   */
  private final class WordBoundaryAssertion(val negated: Boolean)
      extends Matcher(KindWordBoundaryAssertion) {
    def definitelyNotEmpty: Boolean = false

    def apply(x: MatchState, c: MatchContinuation): MatchResult = {
      import WordBoundaryAssertion._
      val a = isWordChar(x.input, x.endIndex - 1)
      val b = isWordChar(x.input, x.endIndex)
      val isBoundary = a != b
      if (isBoundary != negated)
        c(x)
      else
        Failure
    }

    def codegen(buffer: ArrayList[Int], strings: ArrayList[String],
        codePointSets: ArrayList[CodePointSet]): Unit = {
      buffer.add(makeWithArg(KindWordBoundaryAssertion, negated))
    }
  }

  private object WordBoundaryAssertion {
    def isWordChar(input: String, e: Int): Boolean = {
      if (e < 0 || e >= input.length()) {
        false
      } else {
        // https://262.ecma-international.org/15.0/index.html#ASCII-word-characters
        val c = input.codePointAt(e)
        (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || (c == '_')
      }
    }
  }

  /** A positive look-around group of the form `(?= )` or `(?<= )`.
   *
   *  @see [[https://262.ecma-international.org/15.0/index.html#sec-compileassertion]]
   */
  private final class PositiveLookAroundMatcher(val m: Matcher)
      extends Matcher(KindPositiveLookAroundMatcher) {

    def definitelyNotEmpty: Boolean = false

    def apply(x: MatchState, c: MatchContinuation): MatchResult = {
      m(x, y => y) match {
        case Failure =>
          Failure
        case r: MatchState =>
          c(MatchState(x.input, x.endIndex, r.captures))
      }
    }

    def codegen(buffer: ArrayList[Int], strings: ArrayList[String],
        codePointSets: ArrayList[CodePointSet]): Unit = {
      val initInstrIndex = buffer.size()
      buffer.add(KindPositiveLookAroundMatcher) // rewritten later

      m.codegen(buffer, strings, codePointSets)
      buffer.add(KindMatch)

      buffer.set(initInstrIndex, makeWithArg(KindPositiveLookAroundMatcher, buffer.size()))
    }
  }

  /** A negative look-around group of the form `(?! )` or `(?<! )`.
   *
   *  @see [[https://262.ecma-international.org/15.0/index.html#sec-compileassertion]]
   */
  private final class NegativeLookAroundMatcher(val m: Matcher)
      extends Matcher(KindNegativeLookAroundMatcher) {

    def definitelyNotEmpty: Boolean = false

    def apply(x: MatchState, c: MatchContinuation): MatchResult = {
      m(x, y => y) match {
        case _: MatchState =>
          Failure
        case Failure =>
          c(x)
      }
    }

    def codegen(buffer: ArrayList[Int], strings: ArrayList[String],
        codePointSets: ArrayList[CodePointSet]): Unit = {
      val initInstrIndex = buffer.size()
      buffer.add(KindNegativeLookAroundMatcher) // rewritten later

      m.codegen(buffer, strings, codePointSets)
      buffer.add(KindMatch)

      buffer.set(initInstrIndex, makeWithArg(KindNegativeLookAroundMatcher, buffer.size()))
    }
  }

  private sealed abstract class AnyLiteralMatcher(_kind: Int) extends Matcher(_kind)

  /** A forward literal matcher. */
  private final class LiteralMatcher(val literal: String)
      extends AnyLiteralMatcher(KindLiteralMatcher) {
    def definitelyNotEmpty: Boolean = true

    def apply(x: MatchState, c: MatchContinuation): MatchResult = {
      import x._

      val newEndIndex = endIndex + literal.length()
      if (input.startsWith(literal, endIndex) && isCodePointBoundary(input, newEndIndex))
        c(MatchState(input, newEndIndex, captures))
      else
        Failure
    }

    def codegen(buffer: ArrayList[Int], strings: ArrayList[String],
        codePointSets: ArrayList[CodePointSet]): Unit = {
      buffer.add(makeWithArg(KindLiteralMatcher, strings.size()))
      strings.add(literal)
    }
  }

  /** A backward literal matcher. */
  private final class BackwardLiteralMatcher(val literal: String)
      extends AnyLiteralMatcher(KindBackwardLiteralMatcher) {
    def definitelyNotEmpty: Boolean = true

    def apply(x: MatchState, c: MatchContinuation): MatchResult = {
      import x._

      val startIndex = endIndex - literal.length()
      if (startIndex >= 0 && input.startsWith(literal, startIndex) && isCodePointBoundary(
              input, startIndex)) {
        c(MatchState(input, startIndex, captures))
      } else {
        Failure
      }
    }

    def codegen(buffer: ArrayList[Int], strings: ArrayList[String],
        codePointSets: ArrayList[CodePointSet]): Unit = {
      buffer.add(makeWithArg(KindBackwardLiteralMatcher, strings.size()))
      strings.add(literal)
    }
  }

  /** The `.` matcher, which matches any single code point.
   *
   *  @see [[https://262.ecma-international.org/15.0/index.html#sec-compileatom]]
   */
  private object ForwardDotMatcher extends Matcher(KindForwardDotMatcher) {
    def definitelyNotEmpty: Boolean = true

    def apply(x: MatchState, c: MatchContinuation): MatchResult = {
      import x._
      if (endIndex < input.length())
        c(MatchState(input, input.offsetByCodePoints(endIndex, +1), captures))
      else
        Failure
    }

    def codegen(buffer: ArrayList[Int], strings: ArrayList[String],
        codePointSets: ArrayList[CodePointSet]): Unit = {
      buffer.add(KindForwardDotMatcher)
    }
  }

  /** Backward `.` matcher, which matches any single code point.
   *
   *  @see [[https://262.ecma-international.org/15.0/index.html#sec-compileatom]]
   */
  private object BackwardDotMatcher extends Matcher(KindBackwardDotMatcher) {
    def definitelyNotEmpty: Boolean = true

    def apply(x: MatchState, c: MatchContinuation): MatchResult = {
      import x._
      if (endIndex > 0)
        c(MatchState(input, input.offsetByCodePoints(endIndex, -1), captures))
      else
        Failure
    }

    def codegen(buffer: ArrayList[Int], strings: ArrayList[String],
        codePointSets: ArrayList[CodePointSet]): Unit = {
      buffer.add(KindBackwardDotMatcher)
    }
  }

  /** Forward Matcher for a `CodePointSet`.
   *
   *  @see [[https://262.ecma-international.org/15.0/index.html#sec-compileatom]]
   */
  private final class ForwardCharacterSetMatcher(
      val set: CodePointSet, val invert: Boolean, val unicodeIgnoreCase: Boolean)
      extends Matcher(KindForwardCharacterSetMatcher) {

    def definitelyNotEmpty: Boolean = true

    def apply(x: MatchState, c: MatchContinuation): MatchResult = {
      val input = x.input
      val e = x.endIndex

      if (e >= input.length()) {
        Failure
      } else {
        val cp = input.codePointAt(e)
        val found = {
          set.contains(cp) ||
          (unicodeIgnoreCase && existsInSimpleFoldLoopOf(cp, set.contains(_)))
        }
        if (found == invert)
          Failure
        else
          c(MatchState(input, e + Character.charCount(cp), x.captures))
      }
    }

    def codegen(buffer: ArrayList[Int], strings: ArrayList[String],
        codePointSets: ArrayList[CodePointSet]): Unit = {
      val arg = boolToInt(invert) | (boolToInt(unicodeIgnoreCase) << 1) | (codePointSets.size() << 2)
      buffer.add(makeWithArg(KindForwardCharacterSetMatcher, arg))
      codePointSets.add(set)
    }
  }

  /** Backward Matcher for a `CodePointSet`.
   *
   *  @see [[https://262.ecma-international.org/15.0/index.html#sec-compileatom]]
   */
  private final class BackwardCharacterSetMatcher(
      val set: CodePointSet, val invert: Boolean, val unicodeIgnoreCase: Boolean)
      extends Matcher(KindBackwardCharacterSetMatcher) {

    def definitelyNotEmpty: Boolean = true

    def apply(x: MatchState, c: MatchContinuation): MatchResult = {
      val input = x.input
      val e = x.endIndex

      if (e <= 0) {
        Failure
      } else {
        val cp = input.codePointBefore(e)
        val found = {
          set.contains(cp) ||
          (unicodeIgnoreCase && existsInSimpleFoldLoopOf(cp, set.contains(_)))
        }
        if (found == invert)
          Failure
        else
          c(MatchState(input, e - Character.charCount(cp), x.captures))
      }
    }

    def codegen(buffer: ArrayList[Int], strings: ArrayList[String],
        codePointSets: ArrayList[CodePointSet]): Unit = {
      val arg = boolToInt(invert) | (boolToInt(unicodeIgnoreCase) << 1) | (codePointSets.size() << 2)
      buffer.add(makeWithArg(KindBackwardCharacterSetMatcher, arg))
      codePointSets.add(set)
    }
  }

  private def makeCharacterSetMatcher(set: CodePointSet, invert: Boolean,
      unicodeIgnoreCase: Boolean, forward: Boolean): Matcher = {
    if (forward)
      new ForwardCharacterSetMatcher(set, invert, unicodeIgnoreCase)
    else
      new BackwardCharacterSetMatcher(set, invert, unicodeIgnoreCase)
  }

  /** A capturing group.
   *
   *  @see [[https://262.ecma-international.org/15.0/index.html#sec-compileatom]]
   */
  private final class CapturingGroupMatcher(val number: Int, val m: Matcher, val forward: Boolean)
      extends Matcher(KindCapturingGroupMatcher) {
    def definitelyNotEmpty: Boolean = m.definitelyNotEmpty

    def apply(x: MatchState, c: MatchContinuation): MatchResult = {
      m(x,
          { y =>
            val xe = x.endIndex
            val ye = y.endIndex
            val cap =
              if (forward) y.captures.set(number, xe, ye)
              else y.captures.set(number, ye, xe)
            c(MatchState(y.input, ye, cap))
          })
    }

    def codegen(buffer: ArrayList[Int], strings: ArrayList[String],
        codePointSets: ArrayList[CodePointSet]): Unit = {
      val (startIndex, endIndex) =
        if (forward) (number * 2, number * 2 + 1)
        else (number * 2 + 1, number * 2)

      buffer.add(makeWithArg(KindSaveIndex, startIndex))
      m.codegen(buffer, strings, codePointSets)
      buffer.add(makeWithArg(KindSaveIndex, endIndex))
    }
  }

  private final class RecordCaptureMatcher(val origIndex: Int, val groupNumber: Int)
      extends Matcher(KindRecordCaptureMatcher) {
    def definitelyNotEmpty: Boolean = false

    def apply(x: MatchState, c: MatchContinuation): MatchResult = null

    def codegen(buffer: ArrayList[Int], strings: ArrayList[String],
        codePointSets: ArrayList[CodePointSet]): Unit = ()
  }

  /** An explicit non-capturing group meant to prevent unintended fusion. */
  private final class NonCapturingGroupMatcher(val m: Matcher)
      extends Matcher(KindNonCapturingGroupMatcher) {
    def definitelyNotEmpty: Boolean = m.definitelyNotEmpty

    def apply(x: MatchState, c: MatchContinuation): MatchResult = m(x, c)

    def codegen(buffer: ArrayList[Int], strings: ArrayList[String],
        codePointSets: ArrayList[CodePointSet]): Unit = {
      m.codegen(buffer, strings, codePointSets)
    }
  }

  /** A back reference.
   *
   *  @see [[https://262.ecma-international.org/15.0/index.html#sec-backreference-matcher]]
   */
  private final class BackReferenceMatcher(val groupNumber: Int,
      val unicodeIgnoreCase: Boolean, val forward: Boolean)
      extends Matcher(KindBackReferenceMatcher) {

    def definitelyNotEmpty: Boolean = false

    def apply(x: MatchState, c: MatchContinuation): MatchResult = {
      val input = x.input
      val cap = x.captures
      val r = cap.get(groupNumber)

      if (r._1 < 0) {
        // That group was not matched; match an empty string
        c(x)
      } else {
        val e = x.endIndex
        val rs = r._1
        val re = r._2
        val len = re - rs

        val captured = input.substring(rs, re)

        if (forward) {
          val f = e + len
          if (input.startsWith(captured, e) && isCodePointBoundary(input, f))
            c(MatchState(input, f, cap))
          else
            Failure
        } else {
          val f = e - len
          if (f >= 0 && input.startsWith(captured, f) && isCodePointBoundary(input, f))
            c(MatchState(input, f, cap))
          else
            Failure
        }
      }
    }

    def codegen(buffer: ArrayList[Int], strings: ArrayList[String],
        codePointSets: ArrayList[CodePointSet]): Unit = {
      val arg = boolToInt(forward) | (boolToInt(unicodeIgnoreCase) << 1) | (groupNumber << 2)
      buffer.add(makeWithArg(KindBackReferenceMatcher, arg))
    }
  }

  private def isCodePointBoundary(input: String, index: Int): Boolean = {
    index == 0 ||
    index == input.length() ||
    !Character.isSurrogatePair(input.charAt(index - 1), input.charAt(index))
  }

  // !!! Lots of copy-paste with IndicesBuilder.Parser

  private final class Parser(pattern0: String, unicodeIgnoreCase: Boolean) {
    /* Use an additional ')' at the end of the string so that we don't have to
     * check `pIndex < pattern.length` all the time.
     */
    private[this] val pattern: String = pattern0 + ')'

    private[this] var pIndex: Int = 0
    private[this] var forward: Boolean = true

    val groupNodeMap = new ArrayList[Matcher]()
    groupNodeMap.add(null) // index 0 is not used

    def parsedGroupCount: Int = groupNodeMap.size() - 1

    def parseTopLevel(): Matcher =
      parseInsideParensAndClosingParen()

    private def parseInsideParensAndClosingParen(): Matcher = {
      // scalastyle:off return
      val alternatives = new ArrayList[Matcher]() // completed alternatives
      var sequence = new ArrayList[Matcher]() // current sequence

      // Explicitly take the sequence, otherwise we capture a `var`
      def completeSequence(sequence: ArrayList[Matcher]): Matcher =
        makeMatchSequence(sequence, forward)

      while (true) {
        val groupCountBeforeBaseNode = parsedGroupCount
        val dispatchCP = pattern.codePointAt(pIndex)

        val baseNode = (dispatchCP: @switch) match {
          case '|' =>
            // Complete one alternative
            alternatives.add(completeSequence(sequence))
            sequence = new ArrayList[Matcher]()
            pIndex += 1
            null

          case ')' =>
            // Complete the last alternative
            pIndex += 1 // go past the closing paren
            val lastAlternative = completeSequence(sequence)
            if (alternatives.size() == 0) {
              return lastAlternative
            } else {
              alternatives.add(lastAlternative)
              return makeAlternativesMatcher(alternatives)
            }

          case '(' =>
            val indicator = pattern.substring(pIndex + 1, pIndex + 3)
            if (indicator == "?=" || indicator == "?!") {
              // Look-ahead group
              pIndex += 3
              val savedForward = forward
              forward = true
              val inner = parseInsideParensAndClosingParen()
              forward = savedForward
              if (indicator == "?=")
                new PositiveLookAroundMatcher(inner)
              else
                new NegativeLookAroundMatcher(inner)
            } else if (indicator == "?<") {
              // Look-behind group, which must be ?<= or ?<!
              val fullIndicator = pattern.substring(pIndex + 1, pIndex + 4)
              pIndex += 4
              val savedForward = forward
              forward = false
              val inner = parseInsideParensAndClosingParen()
              forward = savedForward
              if (fullIndicator == "?<=")
                new PositiveLookAroundMatcher(inner)
              else
                new NegativeLookAroundMatcher(inner)
            } else if (indicator == "?:") {
              // Non-capturing group
              pIndex += 3
              val inner = parseInsideParensAndClosingParen()
              // Wrap literal matchers so that they do not merge with their neighbors
              if (inner.isInstanceOf[AnyLiteralMatcher])
                new NonCapturingGroupMatcher(inner)
              else
                inner
            } else if (indicator == "?>") {
              // Atomic group (not supported by js.RegExp)
              pIndex += 3
              val inner = parseInsideParensAndClosingParen()
              new AtomicMatcher(inner)
            } else {
              // Capturing group
              pIndex += 1
              val groupIndex = groupNodeMap.size()
              groupNodeMap.add(null) // reserve slot before parsing inner
              val inner = parseInsideParensAndClosingParen()
              val groupNode = new CapturingGroupMatcher(groupIndex, inner, forward)
              groupNodeMap.set(groupIndex, groupNode)
              groupNode
            }

          case '.' =>
            pIndex += 1
            if (forward)
              ForwardDotMatcher
            else
              BackwardDotMatcher

          case '^' =>
            pIndex += 1
            CaretAssertion

          case '$' =>
            pIndex += 1
            DollarAssertion

          case '\\' =>
            pIndex += 1
            val c = pattern.charAt(pIndex)

            if (isDigit(c)) {
              // it is a back reference; parse all following digits
              new BackReferenceMatcher(parseInt(), unicodeIgnoreCase, forward)
            } else {
              pIndex += 1 // c

              (c: @switch) match {
                case 'b' | 'B' =>
                  if (unicodeIgnoreCase) {
                    throw new AssertionError(
                        s"PatternCompiler was not supposed to generate \\$c with the 'i' flag")
                  }
                  new WordBoundaryAssertion(negated = c == 'B')
                case 'p' | 'P' =>
                  makeCharacterSetMatcher(parseUnicodePropertyWithBraces(),
                      invert = c == 'P', unicodeIgnoreCase, forward)
                case _ =>
                  makeSingleCodePointMatcher(c, forward)
              }
            }

          case '[' =>
            pIndex += 1
            val invert = pattern.charAt(pIndex) == '^'
            if (invert)
              pIndex += 1
            val set = parseCharacterClass()
            pIndex += 1 // ']'
            makeCharacterSetMatcher(set, invert, unicodeIgnoreCase, forward)

          case _ =>
            val start = pIndex
            pIndex += Character.charCount(dispatchCP)
            makeSingleCodePointMatcher(dispatchCP, forward)
        }

        if (baseNode ne null) { // null if we just completed an alternative
          val groupCountAfterBaseNode = parsedGroupCount

          def finishRepeater(min: Int, max: Int): Unit = {
            var greedy = true
            var possessive = false
            if (pattern.charAt(pIndex) == '?') {
              greedy = false
              pIndex += 1
            } else if (pattern.charAt(pIndex) == '+') {
              possessive = true
              pIndex += 1
            }

            val repeatMatcher = makeRepeatMatcher(baseNode, min, max, greedy, possessive,
                parenIndex = groupCountBeforeBaseNode,
                parenCount = groupCountAfterBaseNode - groupCountBeforeBaseNode)
            sequence.add(repeatMatcher)
          }

          (pattern.charAt(pIndex): @switch) match {
            case '+' =>
              pIndex += 1
              finishRepeater(min = 1, max = RepeatMatcher.MaxInfinity)

            case '*' =>
              pIndex += 1
              finishRepeater(min = 0, max = RepeatMatcher.MaxInfinity)

            case '?' =>
              pIndex += 1
              finishRepeater(min = 0, max = 1)

            case '{' =>
              pIndex += 1
              val min = parseInt()
              val max = if (pattern.charAt(pIndex) != ',') {
                min
              } else {
                pIndex += 1
                if (pattern.charAt(pIndex) != '}')
                  parseInt()
                else
                  RepeatMatcher.MaxInfinity
              }
              pIndex += 1 // '}'
              finishRepeater(min, max)

            case _ =>
              val sequenceLen = sequence.size()
              if (sequenceLen != 0) {
                // Merge consecutive literal matchers
                (sequence.get(sequenceLen - 1), baseNode) match {
                  case (prev: LiteralMatcher, baseNode: LiteralMatcher) =>
                    val fused = new LiteralMatcher(prev.literal + baseNode.literal)
                    sequence.set(sequenceLen - 1, fused)
                  case (prev: BackwardLiteralMatcher, baseNode: BackwardLiteralMatcher) =>
                    val fused = new BackwardLiteralMatcher(prev.literal + baseNode.literal)
                    sequence.set(sequenceLen - 1, fused)
                  case _ =>
                    sequence.add(baseNode)
                }
              } else {
                sequence.add(baseNode)
              }
          }
        }
      }

      throw null // unreachable
      // scalastyle:on return
    }

    @inline
    private def isDigit(c: Char): Boolean = c >= '0' && c <= '9'

    private def parseInt(): Int = {
      val pattern = this.pattern // local copy

      val startIndex = pIndex
      while (isDigit(pattern.charAt(pIndex)))
        pIndex += 1
      Integer.parseInt(pattern.substring(startIndex, pIndex))
    }

    private def makeSingleCodePointMatcher(cp: Int, forward: Boolean): Matcher = {
      if (unicodeIgnoreCase) {
        makeCharacterSetMatcher(
            CodePointSet.single(cp),
            invert = false,
            unicodeIgnoreCase = true,
            forward)
      } else {
        val literal = Character.toString(cp)
        if (forward)
          new LiteralMatcher(literal)
        else
          new BackwardLiteralMatcher(literal)
      }
    }

    private def parseCharacterClass(): CodePointSet = {
      val pattern = this.pattern // local copy

      var result: CodePointSet = CodePointSet.Empty

      while (pattern.charAt(pIndex) != ']') {
        val cp1 = pattern.codePointAt(pIndex)
        pIndex += Character.charCount(cp1)

        var wasPCharacterClass = false

        val cpStart = if (cp1 == '\\') {
          val cpStart = pattern.charAt(pIndex)
          pIndex += 1
          if (cpStart == 'p' || cpStart == 'P') {
            val set = parseUnicodePropertyWithBraces()
            if (cpStart == 'p')
              result = result.union(set)
            else
              result = result.union(set.complement())
            wasPCharacterClass = true
          }
          cpStart
        } else {
          cp1
        }

        if (!wasPCharacterClass) {
          if (pattern.charAt(pIndex) == '-') {
            pIndex += 1
            val cp2 = pattern.codePointAt(pIndex)
            pIndex += Character.charCount(cp2)

            val cpEnd = if (cp2 == '\\') {
              pIndex += 1
              pattern.charAt(pIndex - 1)
            } else {
              cp2
            }

            result = result.unionInclusiveRange(cpStart, cpEnd)
          } else {
            result = result.unionOneCodePoint(cpStart)
          }
        }
      }

      result
    }

    private def parseUnicodePropertyWithBraces(): CodePointSet = {
      LinkingInfo.linkTimeIf(LinkingInfo.esVersion >= LinkingInfo.ESVersion.ES2018) {
        pIndex += 1 // '{'
        val startIndex = pIndex
        while (pattern.charAt(pIndex) != '}')
          pIndex += 1
        pIndex += 1 // '}'
        CodePointSet.getProperty(pattern.substring(startIndex, pIndex - 1))
      } {
        // Don't link the giant tables in UnicodeProperties if we cannot use them
        throw new AssertionError(
            "PatternCompiler should have rejected Unicode properties")
      }
    }
  }
}
