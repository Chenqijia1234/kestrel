package kestrel.analysis

enum TypeRef {
  case RType(type_ : Type)
  case RTypeVar(typeVar: TypeVar)
}
