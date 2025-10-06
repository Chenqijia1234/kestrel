package kestrel
import kestrel.ast._
import scala.util.parsing.combinator.RegexParsers

object Parser extends RegexParsers {
  // literals
  def number: Parser[Expr] = """\d+(\.\d*)?""".r ^^ { v =>
    NumberLiteral(v.toDouble)
  }
  def str: Parser[Expr] = "\"" ~> """([^"]*|\\")""".r <~ "\"" ^^ {
    StrLiteral(_)
  }
  def ident: Parser[Ident] = """[a-zA-Z_][a-zA-Z0-9_]*""".r ^^ {
    Ident(_)
  }
  def bool: Parser[Expr] =
    ("true" | "false") ^^ { v => BoolLiteral(v.toBoolean) }
  def nil: Parser[Expr] = "null" ^^^ NullLiteral
  def array: Parser[Expr] =
    "[" ~> repsep(expr, ",") <~ "]" ^^ { ArrayLiteral(_) }
  def paramList: Parser[List[Ident]] =
    repsep(ident, ",")
  def lambda: Parser[Expr] =
    ("fn" ~ "(" ~> paramList <~ (")")) ~ block ^^ { case params ~ body =>
      LambdaLiteral(params, body)
    }
  // expressions
  def block: Parser[Block] =
    "{" ~> repsep(expr, ";") ~ ";".? <~ "}" ^^ {
      case exprs ~ None    => Block(exprs.init, Some(exprs.last))
      case exprs ~ Some(_) => Block(exprs, None)
    }
  def ifExpr: Parser[If] =
    ("if" ~ "(" ~> expr <~ ")") ~ (block ~ opt("else" ~> block)) ^^ {
      case cond ~ (thenBranch ~ Some(elseBranch)) =>
        If(cond, thenBranch, Some(elseBranch))
      case cond ~ (thenBranch ~ None) =>
        If(cond, thenBranch, None)
    }
  def whileExpr: Parser[While] =
    ("while" ~ "(" ~> expr <~ ")") ~ block ^^ { case cond ~ body =>
      While(cond, body)
    }
  def letExpr: Parser[Let] =
    ("let" ~ "(" ~> ident <~ ")") ~ ("=" ~> expr) ^^ { case name ~ value =>
      Let(name.name, value)
    }
  def returnExpr: Parser[Return] =
    ("return" ~> expr.?) ^^ { Return(_) }
  def callExpr: Parser[Call] = primary ~ ("(" ~> repsep(expr, ",") <~ ")") ^^ {
    case func ~ args => Call(func, args)
  }
  def atom = callExpr | primary
  def unary: Parser[Expr] =
    opt("-" | "!") ~ atom ^^ {
      case Some(op) ~ expr =>
        UnOp(
          op match {
            case "-" => UnOpType.Neg
            case "!" => UnOpType.Not
          },
          expr
        )
      case None ~ expr => expr
    }
  def factor: Parser[Expr] = unary ~ rep("*" ~ unary | "/" ~ unary) ^^ {
    case left ~ ops =>
      ops.foldLeft(left) {
        case (x, "*" ~ y) => BinOp(x, BinOpType.Mul, y)
        case (x, "/" ~ y) => BinOp(x, BinOpType.Div, y)
        case _            => ???
      }
  }
  def term: Parser[Expr] = factor ~ rep("+" ~ factor | "-" ~ factor) ^^ {
    case left ~ ops =>
      ops.foldLeft(left) {
        case (x, "+" ~ y) => BinOp(x, BinOpType.Add, y)
        case (x, "-" ~ y) => BinOp(x, BinOpType.Sub, y)
        case _            => ???
      }
  }
  def comparison: Parser[Expr] =
    term ~ rep(("==" | "!=" | "<=" | ">=" | "<" | ">") ~ term) ^^ {
      case left ~ ops =>
        ops.foldLeft(left) {
          case (x, "==" ~ y) => BinOp(x, BinOpType.Eq, y)
          case (x, "!=" ~ y) => BinOp(x, BinOpType.Ne, y)
          case (x, "<=" ~ y) => BinOp(x, BinOpType.Le, y)
          case (x, ">=" ~ y) => BinOp(x, BinOpType.Ge, y)
          case (x, "<" ~ y)  => BinOp(x, BinOpType.Lt, y)
          case (x, ">" ~ y)  => BinOp(x, BinOpType.Gt, y)
          case _             => ???
        }
    }
  def andOr: Parser[Expr] =
    comparison ~ rep(("and" | "or") ~ comparison) ^^ { case left ~ ops =>
      ops.foldLeft(left) {
        case (x, "and" ~ y) => BinOp(x, BinOpType.And, y)
        case (x, "or" ~ y)  => BinOp(x, BinOpType.Or, y)
        case _              => ???
      }
    }
  def assignExpr: Parser[Expr] =
    andOr | (ident <~ "=") ~ assignExpr ^^ { case name ~ value =>
      Assign(name.name, value)
    }

  def primary: Parser[Expr] =
    number | str | bool | nil | ifExpr
      | whileExpr | letExpr | returnExpr | array
      | lambda | ident
      | "(" ~> expr <~ ")"
  def expr: Parser[Expr] = assignExpr
  def apply(input: String): ParseResult[Expr] = parseAll(expr, input)
}
