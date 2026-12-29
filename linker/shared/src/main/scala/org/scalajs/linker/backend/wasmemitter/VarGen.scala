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

package org.scalajs.linker.backend.wasmemitter

import org.scalajs.ir.Names._
import org.scalajs.ir.Trees.{JSUnaryOp, JSBinaryOp, MemberNamespace}
import org.scalajs.ir.Types._
import org.scalajs.ir.WellKnownNames._

import org.scalajs.linker.backend.webassembly.Identitities._

import SpecialNames._

/** Manages generation of non-local IDs.
 *
 *  `LocalID`s and `LabelID`s are directly managed by `FunctionBuilder` instead.
 */
object VarGen {

  object genGlobalID {
    final case class forModuleInstance(className: ClassName) extends GlobalID
    final case class forModuleInitFlag(className: ClassName) extends GlobalID
    final case class forJSClassValue(className: ClassName) extends GlobalID

    final case class forVTable(typeRef: NonArrayTypeRef) extends GlobalID

    object forVTable {
      def apply(className: ClassName): forVTable =
        forVTable(ClassRef(className))
    }

    /** vtable of the arrays of primitives and of `jl.Object[]`.
     *
     *  Most arrays are of these types. Therefore it is worth it to store their
     *  vtables in dedicated globals, for quick access.
     *
     *  The vtables or other reference types (so-called specific array types)
     *  are dynamically created by the `specificArrayTypeData` helper and
     *  stored in their component type data's `arrayOf` field.
     */
    final case class forArrayVTable(baseTypeRef: NonArrayTypeRef) extends GlobalID

    final case class forJSPrototype(className: ClassName) extends GlobalID

    final case class forStaticField(fieldName: FieldName) extends GlobalID

    case object lastIDHashCode extends GlobalID

    // No-JS Wasm only
    case object stringLiteralCache extends GlobalID
    case object emptyString extends GlobalID

    /** A `GlobalID` for a JS helper global.
     *
     *  Its `toString()` is guaranteed to correspond to the import name of the helper.
     */
    sealed abstract class JSHelperGlobalID extends GlobalID

    case object undef extends JSHelperGlobalID
    case object bFalse extends JSHelperGlobalID
    case object bTrue extends JSHelperGlobalID
    case object idHashCodeMap extends JSHelperGlobalID

    // for custom descriptors
    case object jsErrorProto extends JSHelperGlobalID
  }

  object genFunctionID {
    final case class forMethod(namespace: MemberNamespace,
        className: ClassName, methodName: MethodName)
        extends FunctionID

    final case class forTableEntry(className: ClassName, methodName: MethodName) extends FunctionID

    final case class forExport(exportedName: String) extends FunctionID
    final case class forTopLevelExportSetter(exportedName: String) extends FunctionID
    final case class forPrivateJSFieldGetter(fieldName: FieldName) extends FunctionID
    final case class forPrivateJSFieldSetter(fieldName: FieldName) extends FunctionID

    final case class forExportedMethod(className: ClassName, exportedName: String)
        extends FunctionID

    final case class forExportedPropGetter(className: ClassName, exportedName: String)
        extends FunctionID

    final case class forExportedPropSetter(className: ClassName, exportedName: String)
        extends FunctionID

    final case class loadModule(className: ClassName) extends FunctionID
    final case class newDefault(className: ClassName) extends FunctionID
    final case class instanceTest(className: ClassName) extends FunctionID
    final case class clone(className: ClassName) extends FunctionID
    final case class cloneArray(arrayBaseRef: NonArrayTypeRef) extends FunctionID

    final case class asInstance(targetTpe: Type) extends FunctionID

    final case class arrayGet(baseRef: NonArrayTypeRef) extends FunctionID

    def arrayGetFor(arrayTypeRef: ArrayTypeRef): arrayGet = arrayTypeRef match {
      case ArrayTypeRef(base: PrimRef, 1) => arrayGet(base)
      case _                              => arrayGet(ClassRef(ObjectClass))
    }

    final case class arraySet(baseRef: NonArrayTypeRef) extends FunctionID

    def arraySetFor(arrayTypeRef: ArrayTypeRef): arraySet = arrayTypeRef match {
      case ArrayTypeRef(base: PrimRef, 1) => arraySet(base)
      case _                              => arraySet(ClassRef(ObjectClass))
    }

    final case class isJSClassInstance(className: ClassName) extends FunctionID
    final case class loadJSClass(className: ClassName) extends FunctionID
    final case class createJSClassOf(className: ClassName) extends FunctionID
    final case class preSuperStats(className: ClassName) extends FunctionID
    final case class superArgs(className: ClassName) extends FunctionID
    final case class postSuperStats(className: ClassName) extends FunctionID

    case object start extends FunctionID

    // No-JS Wasm only
    case object hijackedValueToString extends FunctionID
    case object stringLiteral extends FunctionID

    // JS helpers

    /** A `FunctionID` for a JS helper function.
     *
     *  Its `toString()` is guaranteed to correspond to the import name of the helper.
     */
    sealed abstract class JSHelperFunctionID extends FunctionID

    case object sameAnyAnyFallback extends JSHelperFunctionID
    case object sameDoubleAnyFallback extends JSHelperFunctionID
    case object sameIntAnyFallback extends JSHelperFunctionID

    case object isUndef extends JSHelperFunctionID

    final case class box(primRef: PrimRef) extends JSHelperFunctionID {
      override def toString(): String = "b" + primRef.charCode
    }

    final case class unbox(primRef: PrimRef) extends JSHelperFunctionID {
      override def toString(): String = "u" + primRef.charCode
    }

    final case class typeTest(primRef: PrimRef) extends JSHelperFunctionID {
      override def toString(): String = "t" + primRef.charCode
    }

    case object bIFallback extends JSHelperFunctionID
    case object uIFallback extends JSHelperFunctionID

    case object jsValueToStringCall extends JSHelperFunctionID
    case object jsValueToString extends JSHelperFunctionID
    case object booleanToString extends JSHelperFunctionID
    case object intToString extends JSHelperFunctionID
    case object longToString extends JSHelperFunctionID
    case object doubleToString extends JSHelperFunctionID

    case object jsValueType extends JSHelperFunctionID
    case object jsValueDescription extends JSHelperFunctionID
    case object bigintHashCode extends JSHelperFunctionID
    case object symbolDescription extends JSHelperFunctionID
    case object idHashCodeGet extends JSHelperFunctionID
    case object idHashCodeSet extends JSHelperFunctionID

    case object makeTypeError extends JSHelperFunctionID

    case object jsNewArray extends JSHelperFunctionID
    case object jsNewObject extends JSHelperFunctionID
    case object jsNewNoArg extends JSHelperFunctionID
    case object jsImportMeta extends JSHelperFunctionID
    case object jsAwait extends JSHelperFunctionID
    case object jsDelete extends JSHelperFunctionID
    case object jsForInStart extends JSHelperFunctionID
    case object jsForInNext extends JSHelperFunctionID
    case object jsIsTruthy extends JSHelperFunctionID

    case object jsSuperSelect extends JSHelperFunctionID
    case object jsSuperSelectSet extends JSHelperFunctionID

    // Wasm internal helpers

    case object typeDataName extends FunctionID
    case object createClassOf extends FunctionID
    case object getClassOf extends FunctionID
    case object specificArrayTypeData extends FunctionID
    case object valueDescription extends FunctionID
    case object classCastException extends FunctionID
    case object asSpecificRefArray extends FunctionID
    case object throwArrayStoreException extends FunctionID
    case object throwArrayIndexOutOfBoundsException extends FunctionID
    case object throwNegativeArraySizeException extends FunctionID
    case object throwNullPointerException extends FunctionID
    case object checkedStringCharAt extends FunctionID
    case object checkedStringCodePointAt extends FunctionID
    case object checkedSubstringStart extends FunctionID
    case object checkedSubstringStartEnd extends FunctionID
    case object throwModuleInitError extends FunctionID
    case object isInstance extends FunctionID
    case object isAssignableFrom extends FunctionID
    case object cast extends FunctionID
    case object getComponentType extends FunctionID
    case object getSuperClass extends FunctionID
    case object newArray extends FunctionID
    case object doubleIsFloat extends FunctionID
    case object anyGetClass extends FunctionID
    case object anyGetClassName extends FunctionID
    case object intGetTypeData extends FunctionID
    case object doubleGetTypeData extends FunctionID
    case object anyGetTypeData extends FunctionID
    case object identityHashCode extends FunctionID
    case object searchReflectiveProxy extends FunctionID

    // Implementation of === for several combinations of types
    case object sameFloatFloat extends FunctionID
    case object sameDoubleDouble extends FunctionID
    case object sameDoubleAny extends FunctionID
    case object sameAnyDouble extends FunctionID
    case object sameIntAny extends FunctionID
    case object sameAnyInt extends FunctionID
    case object sameStringAny extends FunctionID
    case object sameAnyString extends FunctionID
    case object sameAnyAny extends FunctionID

    private final case class SpecializedArrayCopyID(arrayBaseRef: NonArrayTypeRef)
        extends FunctionID

    def specializedArrayCopy(arrayTypeRef: ArrayTypeRef): FunctionID = {
      val baseRef = arrayTypeRef match {
        case ArrayTypeRef(baseRef: PrimRef, 1) => baseRef
        case _                                 => ClassRef(ObjectClass)
      }
      SpecializedArrayCopyID(baseRef)
    }

    case object arrayCopyCheckBounds extends FunctionID
    case object slowRefArrayCopy extends FunctionID
    case object genericArrayCopy extends FunctionID

    // String builtins

    object stringBuiltins {
      case object test extends JSHelperFunctionID
      case object fromCharCode extends JSHelperFunctionID
      case object fromCodePoint extends JSHelperFunctionID
      case object charCodeAt extends JSHelperFunctionID
      case object codePointAt extends JSHelperFunctionID
      case object length extends JSHelperFunctionID
      case object concat extends JSHelperFunctionID
      case object substring extends JSHelperFunctionID
      case object equals extends JSHelperFunctionID
    }

    // JS prototypes builtins (from custom descriptors)

    object jsPrototypes {
      case object configureAll extends JSHelperFunctionID
    }

    // No-JS Wasm only
    object wasmString {
      case object stringConcat extends FunctionID
      case object stringEquals extends FunctionID

      /** Mutate the given `wasmString` ref to contain all concatenated characters. */
      case object collapseString extends FunctionID

      /** Returns a full character array of the concatenated strings. */
      case object getWholeChars extends FunctionID

      /** Returns a charCode at the given index. */
      case object charCodeAt extends FunctionID
    }

    // No-JS Wasm only
    final case class arrayToWasmArray(baseRef: PrimRef) extends FunctionID
    final case class wasmArrayToArray(baseRef: PrimRef) extends FunctionID
  }

  object genFieldID {
    final case class forClassInstanceField(name: FieldName) extends FieldID
    final case class forMethodTableEntry(methodName: MethodName) extends FieldID
    final case class captureParam(i: Int) extends FieldID

    object objStruct {
      case object vtable extends FieldID
      case object arrayUnderlying extends FieldID

      /** The cached identity hash code of objects (no-JS Wasm only).
       *
       *  The `identityHashCode` allocates a new value by incrementing the
       *  global `lastIDHashCode`, then stores it in this field if it's not set.
       *  Later calls read the cached value from this field.
       */
      case object idHashCode extends FieldID
    }

    object reflectiveProxy {
      case object methodID extends FieldID
      case object funcRef extends FieldID
    }

    /** Fields of the typeData structs. */
    object typeData {

      /** The JS prototype, only with custom descriptors. */
      case object jsPrototype extends FieldID

      /** The name as nullable string (`externref`).
       *
       *  For primitives and classes, it is initialized with a string constant
       *  when creating the `typeData` struct.
       *
       *  For arrays, it is left `null`, and later computed from the `name` of
       *  their component type by the `typeDataName` helper.
       *
       *  In Wasm-without-JS, `name` is a nullable `wasmString` cache initialized by
       *  `typeDataName` from the fields (`nameOffset`, `nameSize`, and
       *  `nameStringIndex`), or from the component type for arrays.
       *
       *  The contents of this value is specified by `java.lang.Class.getName()`. In particular, for
       *  array types, it obeys the following rules:
       *
       *  - `Array[prim]` where `prim` is a one of the primitive types with `charCode` `X` is
       *    `"[X"`, for example, `"[I"` for `Array[Int]`.
       *  - `Array[pack.Cls]` where `Cls` is a class is `"[Lpack.Cls;"`.
       *  - `Array[nestedArray]` where `nestedArray` is an array type with name `nested` is
       *    `"[nested"`, for example `"⟦I"` for `Array[Array[Int]]` and `"⟦Ljava.lang.String;"`
       *    for `Array[Array[String]]`.¹
       *
       *  ¹ We use the Unicode character `⟦` to represent two consecutive `[` characters in order
       *  not to confuse Scaladoc.
       */
      case object name extends FieldID

      /** The kind of type data, an `i32`.
       *
       *  Possible values are the the `KindX` constants in `EmbeddedConstants`.
       */
      case object kind extends FieldID

      /** A bitset of special (primitive) instance types that are instances of this type, an `i32`.
       *
       *  From 0 to 5, the bits correspond to the values returned by the helper `jsValueType`. In
       *  addition, bits 6 and 7 represent `char` and `long`, respectively.
       */
      case object specialInstanceTypes extends FieldID

      /** Array of the strict ancestor classes of this class.
       *
       *  This is `null` for primitives. For all other types, including JS types, it
       *  contains an array of the typeData of their ancestors that:
       *
       *  - are not themselves (hence the *strict* ancestors),
       *  - have typeData to begin with.
       *
       *  If this class has a `superClass`, the first element is guaranteed to
       *  be the `superClass`. The implementation of `Class_superClass` relies
       *  on that guarantee.
       */
      case object strictAncestors extends FieldID

      /** The typeData of a component of this array type, or `null` if this is not an array type.
       *
       *  For example:
       *
       *  - the `componentType` for class `Foo` is `null`,
       *  - the `componentType` for the array type `Array[Foo]` is the `typeData` of `Foo`.
       */
      case object componentType extends FieldID

      /** The `classOf` value, a nullable `java.lang.Class`, lazily initialized from this typeData.
       *
       *  This field is initialized by the `createClassOf` helper.
       */
      case object classOfValue extends FieldID

      /** The typeData/vtable of an array of this type, a nullable `typeData`, lazily initialized.
       *
       *  This field is initialized by the `specificArrayTypeData` helper.
       *
       *  For example, once initialized,
       *
       *  - in the `typeData` of class `Foo`, it contains the `typeData` of `Array[Foo]`,
       *  - in the `typeData` of `Array[Int]`, it contains the `typeData` of `Array[Array[Int]]`.
       *
       *  This field always remains uninitialized for primitive types and for
       *  `jl.Object`, because `specificArrayTypeData` cannot be called with
       *  any of those as base. The vtables for those types are statically
       *  allocated and stored in dedicated, immutable global variables, like
       *  the vtables of regular classes (see `genGlobalID.forArrayVTable` and
       *  `ClassEmitter.genArrayClasses()`).
       */
      case object arrayOf extends FieldID

      /** The function to clone the object of this type, a nullable function reference.
       *
       *  This field is initialized only with the classes that implement java.lang.Cloneable.
       */
      case object cloneFunction extends FieldID

      /** `isInstance` func ref for top-level JS classes. */
      case object isJSClassInstance extends FieldID

      /** The reflective proxies in this type, used for reflective call on the class at runtime.
       *
       *  This field contains an array of reflective proxy structs, where each struct contains the
       *  ID of the reflective proxy and a reference to the actual method implementation. Reflective
       *  call site should walk through the array to look up a method to call.
       *
       *  See `genSearchReflectivePRoxy` in `HelperFunctions`
       */
      case object reflectiveProxies extends FieldID

      /* The name data as the 3 arguments to `stringLiteral` in no-JS Wasm.
       * In Wasm-without-JS, `typeDataName` uses these fields to initialize `name`
       * for non-array types. Arrays derive their name from their component type.
       */

      case object nameOffset extends FieldID
      case object nameSize extends FieldID
      case object nameStringIndex extends FieldID
    }

    /** Extension of `typeData` for vtables, starting with `jl.Object`. */
    object vtableStruct {
      final case class itableSlot(i: Int) extends FieldID
    }

    /** The magic `data` field of type `(ref typeData)`, injected into `jl.Class`. */
    case object classData extends FieldID

    /** The magic `value` field of box classes. */
    case object boxValue extends FieldID

    object typedClosure {

      /** The `data` field of a typed closure struct. */
      case object data extends FieldID

      /** The `fun` field of a typed closure struct. */
      case object fun extends FieldID
    }

    // No-JS Wasm only
    object wasmString {
      case object chars extends FieldID
      case object length extends FieldID
      case object left extends FieldID
    }
  }

  object genTypeID {
    final case class forClass(className: ClassName) extends TypeID
    final case class captureData(index: Int) extends TypeID
    final case class forVTable(className: ClassName) extends TypeID
    final case class forITable(className: ClassName) extends TypeID
    final case class forTableFunctionType(methodName: MethodName) extends TypeID
    final case class forClosureFunType(closureType: ClosureType) extends TypeID
    final case class forClosureType(closureType: ClosureType) extends TypeID

    val ObjectStruct = forClass(ObjectClass)
    val ClassStruct = forClass(ClassClass)
    val ThrowableStruct = forClass(ThrowableClass)
    val JSExceptionStruct = forClass(JSExceptionClass)

    // Box classes, only used when part of WasmContext.hijackedClassesWithBoxes
    val BooleanStruct = forClass(BoxedBooleanClass)
    val CharStruct = forClass(BoxedCharacterClass)
    val LongStruct = forClass(BoxedLongClass)
    val DoubleStruct = forClass(BoxedDoubleClass)
    val StringStruct = forClass(BoxedStringClass)

    val ObjectVTable: TypeID = forVTable(ObjectClass)

    /** Unused supertype of jl.Object that acts as the type described by `typeData`. */
    case object typeDataDescribed extends TypeID

    case object typeData extends TypeID
    case object reflectiveProxy extends TypeID

    // Array types -- they extend j.l.Object
    case object BooleanArray extends TypeID
    case object CharArray extends TypeID
    case object ByteArray extends TypeID
    case object ShortArray extends TypeID
    case object IntArray extends TypeID
    case object LongArray extends TypeID
    case object FloatArray extends TypeID
    case object DoubleArray extends TypeID
    case object ObjectArray extends TypeID

    // The vtables of array types, used only with custom descriptors
    case object BooleanArrayVTable extends TypeID
    case object CharArrayVTable extends TypeID
    case object ByteArrayVTable extends TypeID
    case object ShortArrayVTable extends TypeID
    case object IntArrayVTable extends TypeID
    case object LongArrayVTable extends TypeID
    case object FloatArrayVTable extends TypeID
    case object DoubleArrayVTable extends TypeID
    case object ObjectArrayVTable extends TypeID

    def forArrayClass(arrayTypeRef: ArrayTypeRef): TypeID = {
      if (arrayTypeRef.dimensions > 1) {
        ObjectArray
      } else {
        arrayTypeRef.base match {
          case BooleanRef => BooleanArray
          case CharRef    => CharArray
          case ByteRef    => ByteArray
          case ShortRef   => ShortArray
          case IntRef     => IntArray
          case LongRef    => LongArray
          case FloatRef   => FloatArray
          case DoubleRef  => DoubleArray
          case _          => ObjectArray
        }
      }
    }

    def forArrayClassVTable(arrayTypeRef: ArrayTypeRef): TypeID = {
      if (arrayTypeRef.dimensions > 1) {
        ObjectArrayVTable
      } else {
        arrayTypeRef.base match {
          case BooleanRef => BooleanArrayVTable
          case CharRef    => CharArrayVTable
          case ByteRef    => ByteArrayVTable
          case ShortRef   => ShortArrayVTable
          case IntRef     => IntArrayVTable
          case LongRef    => LongArrayVTable
          case FloatRef   => FloatArrayVTable
          case DoubleRef  => DoubleArrayVTable
          case _          => ObjectArrayVTable
        }
      }
    }

    case object typeDataArray extends TypeID
    case object reflectiveProxies extends TypeID

    // primitive array types, underlying the Array[T] classes
    case object i8Array extends TypeID
    case object i16Array extends TypeID
    case object i32Array extends TypeID
    case object i64Array extends TypeID
    case object f32Array extends TypeID
    case object f64Array extends TypeID
    case object anyArray extends TypeID

    // other simple arrays
    case object externrefArray extends TypeID
    case object funcrefArray extends TypeID

    // No-JS Wasm only
    case object wasmStringArray extends TypeID

    def underlyingOf(arrayTypeRef: ArrayTypeRef): TypeID = {
      if (arrayTypeRef.dimensions > 1) {
        anyArray
      } else {
        arrayTypeRef.base match {
          case BooleanRef => i8Array
          case CharRef    => i16Array
          case ByteRef    => i8Array
          case ShortRef   => i16Array
          case IntRef     => i32Array
          case LongRef    => i64Array
          case FloatRef   => f32Array
          case DoubleRef  => f64Array
          case _          => anyArray
        }
      }
    }

    case object cloneFunctionType extends TypeID
    case object isJSClassInstanceFuncType extends TypeID
  }

  object genTagID {
    case object exception extends TagID
  }

  object genElemID {
    case object referencedFuncs extends ElemID

    /** Elem segment for the `prototypes` argument to `configureAll`, with custom descriptors. */
    case object configureAllPrototypes extends ElemID

    /** Elem segment for the `functions` argument to `configureAll`, with custom descriptors. */
    case object configureAllFunctions extends ElemID
  }

  object genDataID {

    // No-JS Wasm only
    case object string extends DataID

    /** Data segment for constant arrays whose elements take 2^log2ByteSize bytes. */
    final case class constantArrays(log2ByteSize: Int) extends DataID

    /** Data segment for the `data` argument to `configureAll`, with custom descriptors. */
    case object configureAllData extends DataID
  }

}
