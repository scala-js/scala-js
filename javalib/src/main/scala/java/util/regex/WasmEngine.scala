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

    val parser = new Parser(pattern)
    val root = parser.parseTopLevel()
    val capturesLength = 2 * (1 + parser.parsedGroupCount)

    val program: Program = {
      val builder = new ProgramBuilder(capturesLength)
      root.codegen(builder, forward = true)
      builder.instructions.add(OpMatch)
      builder.build()
    }

    new WasmRegExp(program, global, sticky, unicodeIgnoreCase)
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

    def toIndicesArray(capturesSize: Int): IndicesArray =
      Arrays.copyOf(ranges, capturesSize)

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
  }

  /** Sucessful result of a matching operation.
   *
   *  - `endIndex` is the `Char` offset into the input string after the last
   *    code point matched by the pattern.
   *  - `captures` holds the result of capturing parentheses and other state
   *    variables.
   *
   *  Intermediate `MatchResult`s are used for atomic sub-expressions: atomic
   *  groups, look-aheads and look-behinds.
   *
   *  `MatchResult`s are implicitly nullabel. A `null` value indicates a failed
   *  match.
   */
  private final class MatchResult(val endIndex: Int, val captures: Captures)

  private final val OpForwardLiteralMatcher = 0
  private final val OpBackwardLiteralMatcher = 1
  private final val OpForwardCodePointMatcher = 2
  private final val OpBackwardCodePointMatcher = 3
  private final val OpForwardDotMatcher = 4
  private final val OpBackwardDotMatcher = 5
  private final val OpForwardCodePointSetMatcher = 6
  private final val OpBackwardCodePointSetMatcher = 7
  private final val OpBackReferenceMatcher = 8

  private final val OpCaretAssertion = 9
  private final val OpDollarAssertion = 10
  private final val OpPosWordBoundaryAssertion = 11
  private final val OpNegWordBoundaryAssertion = 12
  private final val OpPositiveLookAroundMatcher = 13
  private final val OpNegativeLookAroundMatcher = 14

  private final val OpAtomicMatcher = 15

  private final val OpSaveIndex = 16
  private final val OpSetZero = 17
  private final val OpErase = 18
  private final val OpJump = 19
  private final val OpSplitNextFirst = 20
  private final val OpSplitTargetFirst = 21
  private final val OpIncAndJumpIfLt = 22
  private final val OpIncAndJumpIfGe = 23
  private final val OpLoopProgressCheck = 24
  private final val OpLoopMinMaxChecks = 25
  private final val OpLoopMinMaxProgressChecks = 26

  private final val OpMatch = 27

  @inline private def makeWithArg(op: Int, arg: Int): Int =
    op | (arg << 5)

  @inline private def makeWithArg(op: Int, arg: Boolean): Int =
    makeWithArg(op, boolToInt(arg))

  private final class ProgramBuilder(capturesLength: Int) {
    private var currentSize: Int = capturesLength
    private var totalSize: Int = capturesLength

    val instructions = new ArrayList[Int]()
    val strings = new ArrayList[String]()
    val codePointSets = new ArrayList[CodePointSet]()

    def allocState(): Int = {
      currentSize += 1
      if (currentSize > totalSize)
        totalSize = currentSize
      currentSize - 1
    }

    def deallocState(index: Int): Unit = {
      if (index != currentSize - 1)
        throw new AssertionError("something's wrong")
      currentSize -= 1
    }

    def build(): Program = {
      val instructionsArray = new Array[Int](instructions.size())
      for (i <- 0 until instructions.size())
        instructionsArray(i) = instructions.get(i)

      val stringsArray =
        if (strings.isEmpty()) null
        else strings.toArray(new Array[String](strings.size()))

      val codePointSetsArray =
        if (codePointSets.isEmpty()) null
        else codePointSets.toArray(new Array[CodePointSet](codePointSets.size()))

      // System.out.println(Arrays.toString(instructionsArray))
      // System.out.println(Arrays.toString(stringsArray.asInstanceOf[Array[AnyRef]]))
      // System.out.println(Arrays.toString(codePointSetsArray.asInstanceOf[Array[AnyRef]]))

      new Program(capturesLength, totalSize, instructionsArray, stringsArray, codePointSetsArray)
    }
  }

  private final class Program(
      val capturesLength: Int,
      val totalStateSize: Int,
      val instructions: Array[Int],
      val strings: Array[String],
      val codePointSets: Array[CodePointSet]
  )

  @inline
  private final class ConfigurationStack {
    private final val InitStackCapacity = 4

    private var indices = new Array[Int](InitStackCapacity)
    private var capturess = new Array[Captures](InitStackCapacity)
    private var pcs = new Array[Int](InitStackCapacity)
    private var size = 0

    @inline def isEmpty: Boolean = size == 0

    // This method is inline exactly twice
    @inline def push(index: Int, captures: Captures, pc: Int): Unit = {
      if (size == indices.length) {
        val newCapacity = 2 * size
        indices = Arrays.copyOf(indices, newCapacity)
        capturess = Arrays.copyOf(capturess, newCapacity)
        pcs = Arrays.copyOf(pcs, newCapacity)
      }
      indices(size) = index
      capturess(size) = captures
      pcs(size) = pc
      size += 1
    }

    // This method is inlined exactly once
    @inline def pop(): (Int, Captures, Int) = {
      size -= 1
      (indices(size), capturess(size), pcs(size))
    }
  }

  /** Corresponds to a `js.RegExp`. */
  final class WasmRegExp(program: Program, global: Boolean, sticky: Boolean,
      unicodeIgnoreCase: Boolean) {

    private val canOnlyMatchAtStart = program.instructions(0) == OpCaretAssertion
    private val globalOrSticky = global || sticky

    var lastIndex: Int = 0

    def exec(input: String): WasmExecResult = {
      // https://tc39.es/ecma262/multipage/text-processing.html#sec-regexpbuiltinexec

      // Step 2
      var lastIndex = this.lastIndex

      // Step 7: If global is false and sticky is false, set lastIndex to 0.
      if (!globalOrSticky)
        lastIndex = 0

      val initCaptures = new Captures(program.capturesLength, program.totalStateSize)

      // Step 13

      val length = input.length()

      val r = if (lastIndex > length) {
        // Already failed
        null
      } else if (canOnlyMatchAtStart || sticky) {
        // We only get one chance
        val r = coreAlgorithm(input, lastIndex, initCaptures, 0)
        if (r == null)
          lastIndex = lastIndex + 1
        r
      } else {
        // Loop until we find a match
        @inline @tailrec
        def loop(): MatchResult = {
          val r = coreAlgorithm(input, lastIndex, initCaptures, 0)
          if (r == null && lastIndex != length) {
            lastIndex += charCountAt(input, lastIndex)
            loop()
          } else {
            r
          }
        }
        loop()
      }

      if (r == null) {
        if (globalOrSticky && lastIndex > length)
          lastIndex = 0
        null
      } else {
        // Step 14
        val e = r.endIndex

        // Step 16
        if (globalOrSticky)
          this.lastIndex = e

        val captures = r.captures.toIndicesArray(program.capturesLength)
        captures(0) = lastIndex
        captures(1) = e
        new WasmExecResult(input, captures)
      }
    }

    def charCountAt(input: String, index: Int): Int = {
      val isSupplementary = {
        Character.isHighSurrogate(input.charAt(index)) && // unlikely
        (index < input.length() - 1 && Character.isLowSurrogate(input.charAt(index + 1)))
      }
      if (isSupplementary) 2 else 1
    }

    def charCountBefore(input: String, index: Int): Int = {
      val isSupplementary = {
        Character.isLowSurrogate(input.charAt(index - 1)) && // unlikely
        (index > 1 && Character.isHighSurrogate(input.charAt(index - 2)))
      }
      if (isSupplementary) 2 else 1
    }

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

    @noinline
    private def containedInSimpleFoldLoopOf(cp1: Int, cp2: Int): Boolean =
      existsInSimpleFoldLoopOf(cp1, _ == cp2)

    /** Like `s1.regionMatches(unicodeIgnoreCase, i1, s2, i2, len)`, but assumes correct bounds. */
    private def regionMatches(s1: String, o1: Int, s2: String, o2: Int, len: Int): Boolean = {
      // scalastyle:off return
      if (unicodeIgnoreCase) {
        // When ignoring case, we must work by code points
        var i = 0
        while (i != len) {
          val cp1 = s1.codePointAt(o1 + i)
          val cp2 = s2.codePointAt(o2 + i)
          if (cp1 != cp2 && !containedInSimpleFoldLoopOf(cp1, cp2))
            return false
          i += Character.charCount(cp1)
        }
        true
      } else {
        // Here we can work on chars
        var i = 0
        while (i != len) {
          s1.charAt(o1 + i)
          s2.charAt(o2 + i)
          if (s1.charAt(o1 + i) != s2.charAt(o2 + i))
            return false
          i += 1
        }
        true
      }
      // scalastyle:on return
    }

    private def coreAlgorithm(input: String, startIndex: Int,
        startCaptures: Captures, startPC: Int): MatchResult = {

      val program = this.program.instructions

      val inputLen = input.length()

      val stack = new ConfigurationStack()

      @inline @tailrec
      def outerLoop(index: Int, captures: Captures, pc: Int): MatchResult = {
        @inline @tailrec
        def loop(index: Int, captures: Captures, pc: Int): MatchResult = {
          val instruction = program(pc)
          val opCode = instruction & 31

          @inline def opArg: Int =
            instruction >>> 5

          (opCode: @switch) match {
            case OpForwardLiteralMatcher =>
              val literal = this.program.strings(opArg)
              val len = literal.length()
              val endIndex = index + len
              if (Integer.unsigned_<=(endIndex, inputLen) &&
                  regionMatches(input, index, literal, 0, len)) {
                loop(endIndex, captures, pc + 1)
              } else {
                null
              }

            case OpBackwardLiteralMatcher =>
              val literal = this.program.strings(opArg)
              val len = literal.length()
              val endIndex = index - len
              if (endIndex >= 0 && regionMatches(input, endIndex, literal, 0, len))
                loop(endIndex, captures, pc + 1)
              else
                null

            case OpForwardCodePointMatcher =>
              if (index < inputLen) {
                val targetCP = opArg
                val inputCP = input.codePointAt(index)
                if (inputCP == targetCP ||
                    (unicodeIgnoreCase && containedInSimpleFoldLoopOf(inputCP, targetCP))) {
                  loop(index + Character.charCount(inputCP), captures, pc + 1)
                } else {
                  null
                }
              } else {
                null
              }

            case OpBackwardCodePointMatcher =>
              if (index > 0) {
                val targetCP = opArg
                val inputCP = input.codePointBefore(index)
                if (inputCP == targetCP ||
                    (unicodeIgnoreCase && containedInSimpleFoldLoopOf(inputCP, targetCP))) {
                  loop(index - Character.charCount(inputCP), captures, pc + 1)
                } else {
                  null
                }
              } else {
                null
              }

            case OpForwardDotMatcher =>
              if (index < inputLen)
                loop(index + charCountAt(input, index), captures, pc + 1)
              else
                null

            case OpBackwardDotMatcher =>
              if (index > 0)
                loop(index - charCountBefore(input, index), captures, pc + 1)
              else
                null

            case OpForwardCodePointSetMatcher =>
              // https://262.ecma-international.org/15.0/index.html#sec-compileatom

              if (index < inputLen) {
                val arg = opArg
                val invert = (arg & 1) != 0
                val set = this.program.codePointSets(arg >>> 1)

                val cp = input.codePointAt(index)
                val found = {
                  set.contains(cp) ||
                  (unicodeIgnoreCase && existsInSimpleFoldLoopOf(cp, set.contains(_)))
                }
                if (found != invert)
                  loop(index + Character.charCount(cp), captures, pc + 1)
                else
                  null
              } else {
                null
              }

            case OpBackwardCodePointSetMatcher =>
              if (index > 0) {
                val arg = opArg
                val invert = (arg & 1) != 0
                val set = this.program.codePointSets(arg >>> 1)

                val cp = input.codePointBefore(index)
                val found = {
                  set.contains(cp) ||
                  (unicodeIgnoreCase && existsInSimpleFoldLoopOf(cp, set.contains(_)))
                }
                if (found != invert)
                  loop(index - Character.charCount(cp), captures, pc + 1)
                else
                  null
              } else {
                null
              }

            case OpBackReferenceMatcher =>
              val arg = opArg
              val groupNumber = arg >>> 1
              val ref = captures.get(groupNumber)
              if ((ref._1 | ref._2) < 0) {
                // That group was not (fully) matched; match an empty string
                loop(index, captures, pc + 1)
              } else {
                val refStart = ref._1
                val refLen = ref._2 - refStart

                val forward = (arg & 1) != 0
                val endIndex = if (forward) index + refLen else index - refLen
                val lookAt = if (forward) index else endIndex

                if (Integer.unsigned_<=(endIndex, inputLen) &&
                    regionMatches(input, lookAt, input, refStart, refLen)) {
                  loop(endIndex, captures, pc + 1)
                } else {
                  null
                }
              }

            case OpCaretAssertion =>
              if (index == 0)
                loop(index, captures, pc + 1)
              else
                null

            case OpDollarAssertion =>
              if (index == inputLen)
                loop(index, captures, pc + 1)
              else
                null

            case OpPosWordBoundaryAssertion | OpNegWordBoundaryAssertion =>
              def isWordChar(e: Int): Boolean = {
                if (e < 0 || e >= inputLen) {
                  false
                } else {
                  // https://262.ecma-international.org/15.0/index.html#ASCII-word-characters
                  // Since only ASCII chars can match, we can use charAt instead of codePointAt
                  val c = input.charAt(e).toInt
                  val lc = c | 0x20
                  (lc >= 'a' && lc <= 'z') || (c >= '0' && c <= '9') || (c == '_')
                }
              }

              val a = isWordChar(index - 1)
              val b = isWordChar(index)
              val isBoundary = a != b
              val negated = opCode == OpNegWordBoundaryAssertion
              if (isBoundary != negated)
                loop(index, captures, pc + 1)
              else
                null

            case OpPositiveLookAroundMatcher =>
              val r = coreAlgorithm(input, index, captures, pc + 1)
              if (r != null)
                loop(index, r.captures, opArg)
              else
                null

            case OpNegativeLookAroundMatcher =>
              val r = coreAlgorithm(input, index, captures, pc + 1)
              if (r == null)
                loop(index, captures, opArg)
              else
                null

            case OpAtomicMatcher =>
              val r = coreAlgorithm(input, index, captures, pc + 1)
              if (r != null)
                loop(r.endIndex, r.captures, opArg)
              else
                null

            case OpSaveIndex =>
              val newCaptures = captures.setState(opArg, index)
              loop(index, newCaptures, pc + 1)

            case OpSetZero =>
              val newCaptures = captures.setState(opArg, 0)
              loop(index, newCaptures, pc + 1)

            case OpErase =>
              loop(index, captures.erase(parenIndex = opArg, parenCount = program(pc + 1)), pc + 2)

            case OpJump =>
              loop(index, captures, opArg)

            case OpSplitNextFirst =>
              stack.push(index, captures, opArg)
              loop(index, captures, pc + 1)

            case OpSplitTargetFirst =>
              stack.push(index, captures, pc + 1)
              loop(index, captures, opArg)

            case OpIncAndJumpIfLt =>
              val stateIndex = opArg
              val newValue = captures.getState(stateIndex) + 1
              val newCaptures = captures.setState(stateIndex, newValue)
              if (Integer.unsigned_<(newValue, program(pc + 1)))
                loop(index, newCaptures, program(pc + 2))
              else
                loop(index, newCaptures, pc + 3)

            case OpIncAndJumpIfGe =>
              val stateIndex = opArg
              val newValue = captures.getState(stateIndex) + 1
              val newCaptures = captures.setState(stateIndex, newValue)
              if (Integer.unsigned_>=(newValue, program(pc + 1)))
                loop(index, newCaptures, program(pc + 2))
              else
                loop(index, newCaptures, pc + 3)

            case OpLoopProgressCheck =>
              if (index != captures.getState(opArg))
                loop(index, captures, pc + 1)
              else
                null

            case OpLoopMinMaxChecks =>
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

            case OpLoopMinMaxProgressChecks =>
              val counterIndex = opArg
              val counter = captures.getState(counterIndex) + 1
              val newCaptures = captures.setState(counterIndex, counter)

              val min = program(pc + 2)
              if (Integer.unsigned_<(counter, min)) {
                val targetPC = program(pc + 3)
                loop(index, newCaptures, targetPC)
              } else if (counter == min || index != newCaptures.getState(program(pc + 1))) {
                val max = program(pc + 4)
                if (Integer.unsigned_>=(counter, max)) {
                  val targetPC = program(pc + 5)
                  loop(index, newCaptures, targetPC)
                } else {
                  loop(index, newCaptures, pc + 6)
                }
              } else {
                null
              }

            case OpMatch =>
              new MatchResult(index, captures)
          }
        }

        val result = loop(index, captures, pc)

        if (result != null) {
          result
        } else if (stack.isEmpty) {
          null
        } else {
          val (index, captures, pcs) = stack.pop()
          outerLoop(index, captures, pcs)
        }
      }

      outerLoop(startIndex, startCaptures, startPC)
    }
  }

  /** A regular expression node.
   *
   *  It can be compiled to dedicated program code.
   */
  private sealed abstract class Matcher {

    /** Tests whether this matcher only matches non-empty substrings.
     *
     *  When the iteration of a `RepeatMatcher` is definitely non-empty, we
     *  can optimize away the progress checks.
     */
    def definitelyNotEmpty: Boolean

    /** Generates the program code for this matcher. */
    def codegen(builder: ProgramBuilder, forward: Boolean): Unit
  }

  /** A literal matcher.
   *
   *  The string must not be empty, and must not contain any lone surrogate.
   */
  private final class LiteralMatcher(val literal: String) extends Matcher {
    def definitelyNotEmpty: Boolean = true

    def codegen(builder: ProgramBuilder, forward: Boolean): Unit = {
      val buffer = builder.instructions

      val firstCP = literal.codePointAt(0)
      if (literal.length() == Character.charCount(firstCP)) {
        // A single code point, even after we tried to fuse consecutive literals
        val op = if (forward) OpForwardCodePointMatcher else OpBackwardCodePointMatcher
        buffer.add(makeWithArg(op, firstCP))
      } else {
        val op = if (forward) OpForwardLiteralMatcher else OpBackwardLiteralMatcher
        buffer.add(makeWithArg(op, builder.strings.size()))
        builder.strings.add(literal)
      }
    }
  }

  /** A matcher for a single lone surrogate. */
  private final class LoneSurrogateMatcher(cp: Int) extends Matcher {
    def definitelyNotEmpty: Boolean = true

    def codegen(builder: ProgramBuilder, forward: Boolean): Unit = {
      val buffer = builder.instructions

      // A single code point, even after we tried to fuse consecutive literals
      val op = if (forward) OpForwardCodePointMatcher else OpBackwardCodePointMatcher
      buffer.add(makeWithArg(op, cp))
    }
  }

  /** Matcher for a `CodePointSet`.
   *
   *  @see [[https://262.ecma-international.org/15.0/index.html#sec-compileatom]]
   */
  private final class CodePointSetMatcher(set: CodePointSet, invert: Boolean) extends Matcher {
    def definitelyNotEmpty: Boolean = true

    def codegen(builder: ProgramBuilder, forward: Boolean): Unit = {
      import builder._

      val op = if (forward) OpForwardCodePointSetMatcher else OpBackwardCodePointSetMatcher
      val arg = boolToInt(invert) | (codePointSets.size() << 1)
      instructions.add(makeWithArg(op, arg))
      codePointSets.add(set)
    }
  }

  /** Repeat matcher.
   *
   *  @see [[https://262.ecma-international.org/15.0/index.html#sec-runtime-semantics-repeatmatcher-abstract-operation]]
   */
  private final class RepeatMatcher(m: Matcher, min: Int, max: Int,
      greedy: Boolean, parenIndex: Int, parenCount: Int)
      extends Matcher {

    import RepeatMatcher._

    val iterationDefinitelyNotEmpty = m.definitelyNotEmpty

    def definitelyNotEmpty: Boolean = min != 0 && iterationDefinitelyNotEmpty

    def codegen(builder: ProgramBuilder, forward: Boolean): Unit = {
      val buffer = builder.instructions

      val counterStateIndex =
        if (min != 0 || max != RepeatMatcher.MaxInfinity) builder.allocState()
        else -1
      val progressStateIndex =
        if (!iterationDefinitelyNotEmpty && min != max) builder.allocState()
        else -1

      if (counterStateIndex >= 0)
        buffer.add(makeWithArg(OpSetZero, counterStateIndex))

      val startLabel = buffer.size()

      def emitErase(): Unit = {
        if (parenCount != 0) {
          buffer.add(makeWithArg(OpErase, parenIndex))
          buffer.add(parenCount)
        }
      }

      if (progressStateIndex >= 0)
        buffer.add(makeWithArg(OpSaveIndex, progressStateIndex))

      if (min == max) {
        // Exact number of repetitions; we won't need splitting at all

        if (min <= 1) {
          // Just in case; this is pointless, but RepeatMatcher must deal with it
          if (min == 1)
            m.codegen(builder, forward)
        } else {
          emitErase()
          m.codegen(builder, forward)
          buffer.add(makeWithArg(OpIncAndJumpIfLt, counterStateIndex))
          buffer.add(min)
          buffer.add(startLabel)
        }
      } else if (min == 1 && iterationDefinitelyNotEmpty) {
        // Common case for '+'

        emitErase()
        m.codegen(builder, forward)

        if (max != MaxInfinity) {
          buffer.add(makeWithArg(OpIncAndJumpIfGe, counterStateIndex))
          buffer.add(max)
          val endLabel = buffer.size() + 1 + 1
          buffer.add(endLabel)
        }

        if (greedy)
          buffer.add(makeWithArg(OpSplitTargetFirst, startLabel))
        else
          buffer.add(makeWithArg(OpSplitNextFirst, startLabel))
      } else if (min == 0) {
        // Common case for '*' and '?'; maybe a non-zero maximum bound

        val initSplitIndex = buffer.size()
        buffer.add(OpSplitNextFirst) // we'll rewrite this later

        if (max != 1)
          emitErase()
        m.codegen(builder, forward)

        if (progressStateIndex >= 0)
          buffer.add(makeWithArg(OpLoopProgressCheck, progressStateIndex))

        if (max == MaxInfinity) {
          buffer.add(makeWithArg(OpJump, startLabel))
        } else if (max > 1) {
          buffer.add(makeWithArg(OpIncAndJumpIfLt, counterStateIndex))
          buffer.add(max)
          buffer.add(startLabel)
        }

        val endLabel = buffer.size()
        if (greedy)
          buffer.set(initSplitIndex, makeWithArg(OpSplitNextFirst, endLabel))
        else
          buffer.set(initSplitIndex, makeWithArg(OpSplitTargetFirst, endLabel))
      } else {
        emitErase()
        m.codegen(builder, forward)

        if (progressStateIndex < 0) {
          buffer.add(makeWithArg(OpLoopMinMaxChecks, counterStateIndex))
        } else {
          buffer.add(makeWithArg(OpLoopMinMaxProgressChecks, counterStateIndex))
          buffer.add(progressStateIndex)
        }
        buffer.add(min)
        buffer.add(startLabel)
        buffer.add(max)
        val endLabel = buffer.size() + 1 + 1
        buffer.add(endLabel)

        if (greedy)
          buffer.add(makeWithArg(OpSplitTargetFirst, startLabel))
        else
          buffer.add(makeWithArg(OpSplitNextFirst, startLabel))
      }

      if (progressStateIndex >= 0)
        builder.deallocState(progressStateIndex)
      if (counterStateIndex >= 0)
        builder.deallocState(counterStateIndex)
    }
  }

  private object RepeatMatcher {

    /** Used for the value of `RepeatMatcher.max` signaling that there is no maximum. */
    final val MaxInfinity = -1
  }

  /** Matcher for an atomic group.
   *
   *  This is generated around greedy quantifier to implement the semantics of
   *  possessive quantifiers.
   */
  private final class AtomicMatcher(m: Matcher) extends Matcher {
    def definitelyNotEmpty: Boolean = m.definitelyNotEmpty

    def codegen(builder: ProgramBuilder, forward: Boolean): Unit = {
      val buffer = builder.instructions

      val initInstrIndex = buffer.size()
      buffer.add(OpAtomicMatcher) // rewritten later

      m.codegen(builder, forward)
      buffer.add(OpMatch)

      buffer.set(initInstrIndex, makeWithArg(OpAtomicMatcher, buffer.size()))
    }
  }

  @inline // single call site
  private def makeRepeatMatcher(m: Matcher, min: Int, max: Int,
      greedy: Boolean, possessive: Boolean, parenIndex: Int, parenCount: Int): Matcher = {
    val repeatMatcher = new RepeatMatcher(m, min, max, greedy, parenIndex, parenCount)
    if (possessive)
      new AtomicMatcher(repeatMatcher)
    else
      repeatMatcher
  }

  /** An alternatives node such as `ab|cd`.
   *
   *  Generalized to `n >= 0` alternatives from `MatchTwoAlternatives`.
   *  When `n == 0`, this matcher always fails.
   *
   *  @see [[https://262.ecma-international.org/15.0/index.html#sec-matchtwoalternatives]]
   */
  private final class MatchAlternatives(m1: Matcher, m2: Matcher) extends Matcher {
    def definitelyNotEmpty: Boolean = m1.definitelyNotEmpty && m2.definitelyNotEmpty

    def codegen(builder: ProgramBuilder, forward: Boolean): Unit = {
      val buffer = builder.instructions

      val splitIndex = buffer.size()
      buffer.add(OpSplitNextFirst) // rewritten later

      m1.codegen(builder, forward)
      val jumpIndex = buffer.size()
      buffer.add(OpJump) // rewritten later

      buffer.set(splitIndex, makeWithArg(OpSplitNextFirst, buffer.size()))

      m2.codegen(builder, forward)

      buffer.set(jumpIndex, makeWithArg(OpJump, buffer.size()))
    }
  }

  @inline // single call site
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
  private final class MatchSequence(matchers: ArrayList[Matcher]) extends Matcher {
    def definitelyNotEmpty: Boolean =
      matchers.scalaOps.exists(_.definitelyNotEmpty)

    def codegen(builder: ProgramBuilder, forward: Boolean): Unit = {
      if (forward) {
        for (i <- 0 until matchers.size())
          matchers.get(i).codegen(builder, forward)
      } else {
        var i = matchers.size() - 1
        while (i >= 0) {
          matchers.get(i).codegen(builder, forward)
          i -= 1
        }
      }
    }
  }

  /** A look-around group of the form `(?= )` `(?! )`, `(?<= )` or `(?<! )`.
   *
   *  @see [[https://262.ecma-international.org/15.0/index.html#sec-compileassertion]]
   */
  private final class LookAroundMatcher(m: Matcher, positive: Boolean, forward: Boolean)
      extends Matcher {
    def definitelyNotEmpty: Boolean = false

    def codegen(builder: ProgramBuilder, forward: Boolean): Unit = {
      val buffer = builder.instructions

      val initInstrIndex = buffer.size()
      buffer.add(OpPositiveLookAroundMatcher) // rewritten later

      m.codegen(builder, forward = this.forward) // ignore forward param
      buffer.add(OpMatch)

      val op = if (positive) OpPositiveLookAroundMatcher else OpNegativeLookAroundMatcher
      buffer.set(initInstrIndex, makeWithArg(op, buffer.size()))
    }
  }

  /** A simple matcher without argument. */
  private final class SimpleMatcher(op: Int) extends Matcher {
    def definitelyNotEmpty: Boolean = op == OpForwardDotMatcher

    def codegen(builder: ProgramBuilder, forward: Boolean): Unit = {
      val actualOp =
        if (!forward && op == OpForwardDotMatcher) OpBackwardDotMatcher
        else op
      builder.instructions.add(actualOp)
    }
  }

  private object SimpleMatcher {

    /** The `.` matcher, which matches any single code point.
     *
     *  @see [[https://262.ecma-international.org/15.0/index.html#sec-compileatom]]
     */
    val Dot = new SimpleMatcher(OpForwardDotMatcher)

    /** `^` assertion.
     *
     *  @see [[https://262.ecma-international.org/15.0/index.html#sec-compileassertion]]
     */
    val Caret = new SimpleMatcher(OpCaretAssertion)

    /** `$` assertion.
     *
     *  @see [[https://262.ecma-international.org/15.0/index.html#sec-compileassertion]]
     */
    val Dollar = new SimpleMatcher(OpDollarAssertion)

    /** `\b` assertion, assuming the 'i' flag was not used.
     *
     *  @see [[https://262.ecma-international.org/15.0/index.html#sec-compileassertion]]
     */
    val PosWordBoundary = new SimpleMatcher(OpPosWordBoundaryAssertion)

    /** `\B` assertion, assuming the 'i' flag was not used.
     *
     *  @see [[https://262.ecma-international.org/15.0/index.html#sec-compileassertion]]
     */
    val NegWordBoundary = new SimpleMatcher(OpNegWordBoundaryAssertion)
  }

  /** A capturing group.
   *
   *  @see [[https://262.ecma-international.org/15.0/index.html#sec-compileatom]]
   */
  private final class CapturingGroupMatcher(number: Int, m: Matcher) extends Matcher {
    def definitelyNotEmpty: Boolean = m.definitelyNotEmpty

    def codegen(builder: ProgramBuilder, forward: Boolean): Unit = {
      val buffer = builder.instructions

      val (startIndex, endIndex) =
        if (forward) (number * 2, number * 2 + 1)
        else (number * 2 + 1, number * 2)

      buffer.add(makeWithArg(OpSaveIndex, startIndex))
      m.codegen(builder, forward)
      buffer.add(makeWithArg(OpSaveIndex, endIndex))
    }
  }

  /** A back reference.
   *
   *  @see [[https://262.ecma-international.org/15.0/index.html#sec-backreference-matcher]]
   */
  private final class BackReferenceMatcher(groupNumber: Int) extends Matcher {
    def definitelyNotEmpty: Boolean = false

    def codegen(builder: ProgramBuilder, forward: Boolean): Unit = {
      val buffer = builder.instructions

      val arg = boolToInt(forward) | (groupNumber << 1)
      buffer.add(makeWithArg(OpBackReferenceMatcher, arg))
    }
  }

  // !!! Lots of copy-paste with IndicesBuilder.Parser

  private final class Parser(pattern0: String) {
    /* Use an additional ')' at the end of the string so that we don't have to
     * check `pIndex < pattern.length` all the time.
     */
    private[this] val pattern: String = pattern0 + ')'

    private[this] var pIndex: Int = 0

    var parsedGroupCount: Int = 0

    def parseTopLevel(): Matcher =
      parseInsideParensAndClosingParen()

    private def parseInsideParensAndClosingParen(): Matcher = {
      // scalastyle:off return
      val alternatives = new ArrayList[Matcher]() // completed alternatives
      var sequence = new ArrayList[Matcher]() // current sequence

      while (true) {
        val groupCountBeforeBaseNode = parsedGroupCount
        val dispatchChar = pattern.charAt(pIndex)

        val baseNode = (dispatchChar: @switch) match {
          case '|' =>
            // Complete one alternative
            val altenative =
              if (sequence.size() == 1) sequence.get(0)
              else new MatchSequence(sequence)
            alternatives.add(altenative)
            sequence = new ArrayList[Matcher]()
            pIndex += 1
            null

          case ')' =>
            // Complete the last alternative
            pIndex += 1 // go past the closing paren
            val lastAlternative =
              if (sequence.size() == 1) sequence.get(0)
              else new MatchSequence(sequence)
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
              val inner = parseInsideParensAndClosingParen()
              val positive = indicator == "?="
              new LookAroundMatcher(inner, positive, forward = true)
            } else if (indicator == "?<") {
              // Look-behind group, which must be ?<= or ?<!
              val fullIndicator = pattern.substring(pIndex + 1, pIndex + 4)
              pIndex += 4
              val inner = parseInsideParensAndClosingParen()
              val positive = fullIndicator == "?<="
              new LookAroundMatcher(inner, positive, forward = false)
            } else if (indicator == "?:") {
              // Non-capturing group
              pIndex += 3
              parseInsideParensAndClosingParen()
            } else if (indicator == "?>") {
              // Atomic group (not supported by js.RegExp)
              pIndex += 3
              val inner = parseInsideParensAndClosingParen()
              new AtomicMatcher(inner)
            } else {
              // Capturing group
              pIndex += 1
              parsedGroupCount += 1
              val groupIndex = parsedGroupCount
              val inner = parseInsideParensAndClosingParen()
              new CapturingGroupMatcher(groupIndex, inner)
            }

          case '.' =>
            pIndex += 1
            SimpleMatcher.Dot

          case '^' =>
            pIndex += 1
            SimpleMatcher.Caret

          case '$' =>
            pIndex += 1
            SimpleMatcher.Dollar

          case '\\' =>
            pIndex += 1
            val c = pattern.charAt(pIndex)

            if (isDigit(c)) {
              // it is a back reference; parse all following digits
              new BackReferenceMatcher(parseInt())
            } else {
              pIndex += 1 // c

              (c: @switch) match {
                case 'b' =>
                  SimpleMatcher.PosWordBoundary
                case 'B' =>
                  SimpleMatcher.NegWordBoundary
                case 'p' | 'P' =>
                  new CodePointSetMatcher(parseUnicodePropertyWithBraces(), invert = c == 'P')
                case _ =>
                  new LiteralMatcher("" + c)
              }
            }

          case '[' =>
            pIndex += 1
            val invert = pattern.charAt(pIndex) == '^'
            if (invert)
              pIndex += 1
            val set = parseCharacterClass()
            pIndex += 1 // ']'
            new CodePointSetMatcher(set, invert)

          case _ =>
            pIndex += 1
            if (Character.isSurrogate(dispatchChar)) {
              // slow path
              val nextChar = pattern.charAt(pIndex) // can't get out of bounds
              if (Character.isSurrogatePair(dispatchChar, nextChar)) {
                pIndex += 1
                new LiteralMatcher("" + dispatchChar + nextChar)
              } else {
                // lone surrogate; this is dangerous, we must not let it fuse with neighbors
                new LoneSurrogateMatcher(dispatchChar.toInt)
              }
            } else {
              new LiteralMatcher("" + dispatchChar)
            }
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
