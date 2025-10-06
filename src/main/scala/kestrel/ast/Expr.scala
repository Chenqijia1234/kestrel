package kestrel.ast

import kestrel.analysis.TypeRef

sealed trait Expr {
  var currentType: List[TypeRef] = List()
}

case class Ident(name: String) extends Expr
case class NumberLiteral(value: Double) extends Expr
case class StrLiteral(value: String) extends Expr
case class BoolLiteral(value: Boolean) extends Expr
case class ArrayLiteral(value: List[Expr]) extends Expr
case class LambdaLiteral(params: List[Ident], body: Block) extends Expr
case object NullLiteral extends Expr
case class UnOp(op: UnOpType, expr: Expr) extends Expr
case class BinOp(left: Expr, op: BinOpType, right: Expr) extends Expr
case class Call(func: Expr, args: List[Expr]) extends Expr
case class Block(exprs: List[Expr], ret: Option[Expr]) extends Expr
case class If(cond: Expr, thenBranch: Block, elseBranch: Option[Block])
    extends Expr

case class Let(name: String, value: Expr) extends Expr
case class Assign(name: String, value: Expr) extends Expr
case class Return(value: Option[Expr]) extends Expr // TypeInfo.NEVER
case class While(cond: Expr, body: Block) extends Expr // TypeInfo.Unit
