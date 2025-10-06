package kestrel.ast

sealed trait Decl
case class FuncDecl(name: String, params: List[Ident], body: Block) extends Decl
case class ModuleDecl(name: String, decls: List[Decl]) extends Decl
case class ImportDecl(module: String) extends Decl
