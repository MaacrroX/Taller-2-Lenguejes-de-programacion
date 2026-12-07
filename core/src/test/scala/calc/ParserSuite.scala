package calc

import calc.ast.{Expr, Op}
import calc.ast.Expr.*
import calc.parser.ExprParser
import calc.typeclass.renderizar

class ParserSuite extends munit.FunSuite:

  private def ok(texto: String): Expr =
    ExprParser.parsear(texto) match
      case Right(e)  => e
      case Left(err) => fail(s"No debería fallar: '$texto' -> $err")

  test("número entero y decimal") {
    assertEquals(ok("42"), Num(42))
    assertEquals(ok("3.14"), Num(3.14))
  }

  test("precedencia: * antes que +") {
    assertEquals(ok("1 + 2 * 3"), Bin(Op.Suma, Num(1), Bin(Op.Mult, Num(2), Num(3))))
  }

  test("asociatividad a la izquierda de - y /") {
    assertEquals(ok("10 - 4 - 3"), Bin(Op.Resta, Bin(Op.Resta, Num(10), Num(4)), Num(3)))
    assertEquals(ok("8 / 4 / 2"), Bin(Op.Div, Bin(Op.Div, Num(8), Num(4)), Num(2)))
  }

  test("asociatividad a la derecha de ^") {
    assertEquals(ok("2 ^ 3 ^ 2"), Bin(Op.Pot, Num(2), Bin(Op.Pot, Num(3), Num(2))))
  }

  test("menos unario liga menos que ^: -2^2 = -(2^2)") {
    assertEquals(ok("-2 ^ 2"), Neg(Bin(Op.Pot, Num(2), Num(2))))
  }

  test("paréntesis cambian la precedencia") {
    assertEquals(ok("(1 + 2) * 3"), Bin(Op.Mult, Bin(Op.Suma, Num(1), Num(2)), Num(3)))
  }

  test("variables, llamadas a función y let") {
    assertEquals(ok("x"), Var("x"))
    assertEquals(ok("max(1, y)"), Llamada("max", List(Num(1), Var("y"))))
    assertEquals(ok("let x = 2 in x * x"), Let("x", Num(2), Bin(Op.Mult, Var("x"), Var("x"))))
  }

  test("'letra' es un identificador, no la palabra clave let") {
    assertEquals(ok("letra + 1"), Bin(Op.Suma, Var("letra"), Num(1)))
  }

  test("espacios en blanco se ignoran") {
    assertEquals(ok("  1+2   *3 "), ok("1 + 2 * 3"))
  }

  // ---- casos erróneos y límite ----

  test("errores de sintaxis devuelven Left con la columna") {
    val casos = List("", "1 +", "(1 + 2", "1 + * 2", "2 3", "max(1,", "let = 3 in 1", "3 $ 4")
    casos.foreach { c =>
      assert(ExprParser.parsear(c).isLeft, s"Debería fallar: '$c'")
    }
    val Left(err) = ExprParser.parsear("1 + * 2"): @unchecked
    assert(err.columna >= 3, s"columna inesperada: ${err.columna}")
  }

  test("'in' y 'let' no pueden usarse como variables") {
    assert(ExprParser.parsear("in + 1").isLeft)
  }

  test("ida y vuelta: parsear(renderizar(ast)) == ast") {
    val textos = List(
      "1 + 2 * 3", "(1 + 2) * 3", "2 ^ 3 ^ 2", "(2 ^ 3) ^ 2", "-2 ^ 2", "(-2) ^ 2",
      "10 - (4 - 3)", "max(x, -y) / 2", "let a = 3 in a * (a + 1)", "2 * -3"
    )
    textos.foreach { t =>
      val ast = ok(t)
      assertEquals(ok(ast.renderizar), ast, s"falló ida y vuelta para '$t' (impreso: ${ast.renderizar})")
    }
  }
