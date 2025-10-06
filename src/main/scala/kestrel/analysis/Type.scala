package kestrel.analysis

sealed trait Type

case class TypeVar(id: Int, name: String) extends Type
object TypeVar:
  private var counter = 0
  def fresh(name: String = "a"): TypeVar =
    counter += 1
    TypeVar(counter, name)

case class IntType(size: Int) extends Type
object IntType:
  val int32 = IntType(32)
  val int64 = IntType(64)
  val int = int64
  val uint32 = IntType(32)
  val uint64 = IntType(64)
  val uint = uint64
  val byte = IntType(8)
  val short = IntType(16)
  val char = IntType(16)
  val long = IntType(64)
  val bigint = IntType(128)

case class FloatType(size: Int) extends Type
object FloatType:
  val float32 = FloatType(32)
  val float64 = FloatType(64)
  val float = float64
  val double = float64
  val decimal = FloatType(128)

case class BoolType(value: Boolean) extends Type

case class ArrayType(elem: Type) extends Type
case class FunctionType(params: List[Type], ret: Type) extends Type
case class StructType(fields: List[(String, Type)]) extends Type

// A | B | C | ...
case class UnionType(types: List[Type]) extends Type

// A & B & C & ...
case class SumType(types: List[Type]) extends Type

case class PointerType(elem: Type) extends Type
