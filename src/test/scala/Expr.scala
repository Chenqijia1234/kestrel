import kestrel.Parser
import kestrel.ast._

class ExprTest extends munit.FunSuite {
  test("operator precedence test") {
    val obtained = Parser("1 + 2 * 3").get
    val expected = BinOp(
      NumberLiteral(1.0),
      BinOpType.Add,
      BinOp(
        NumberLiteral(2.0),
        BinOpType.Mul,
        NumberLiteral(3.0)
      )
    )
    assertEquals(obtained, expected)
  }
  test("function call test") {
    val obtained = Parser("foo(1, 2 + 3)").get
    val expected = Call(
      Ident("foo"),
      List(
        NumberLiteral(1.0),
        BinOp(
          NumberLiteral(2.0),
          BinOpType.Add,
          NumberLiteral(3.0)
        )
      )
    )
    assertEquals(obtained, expected)
  }
  test("lambda expression test") {
    val obtained = Parser("fn (x, y) { x + y; }")
    val expected: Expr = LambdaLiteral(
      List(Ident("x"), Ident("y")),
      Block(
        List(
          BinOp(
            Ident("x"),
            BinOpType.Add,
            Ident("y")
          )
        ),
        None
      )
    )
    assertEquals(obtained.get, expected)
  }
}
