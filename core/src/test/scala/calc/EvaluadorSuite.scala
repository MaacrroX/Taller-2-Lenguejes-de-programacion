package calc

import calc.ast.Expr.*
import calc.ast.Op
import calc.eval.{ErrorEval, Evaluador, Simplificador}
import calc.dsl.Sintaxis.*

class EvaluadorSuite extends munit.FunSuite:

  private def valor(r: Either[ErrorCalc, Double]): Double =
    r.fold(err => fail(s"No se esperaba error: $err"), identity)

  test("aritmética básica respetando precedencia") {
    assertEqualsDouble(valor("1 + 2 * 3".calcular), 7.0, 1e-9)
    assertEqualsDouble(valor("(1 + 2) * 3".calcular), 9.0, 1e-9)
    assertEqualsDouble(valor("2 ^ 3 ^ 2".calcular), 512.0, 1e-9)
    assertEqualsDouble(valor("-2 ^ 2".calcular), -4.0, 1e-9)
    assertEqualsDouble(valor("10 % 4".calcular), 2.0, 1e-9)
  }

  test("variables desde el entorno y constantes") {
    assertEqualsDouble(valor("x * 2 + y".calcularCon("x" -> 5.0, "y" -> 1.0)), 11.0, 1e-9)
    assertEqualsDouble(valor("2 * pi".calcular), 2 * math.Pi, 1e-9)
  }

  test("funciones predefinidas") {
    assertEqualsDouble(valor("sqrt(16) + abs(-3)".calcular), 7.0, 1e-9)
    assertEqualsDouble(valor("max(2, min(10, 5))".calcular), 5.0, 1e-9)
  }

  test("let con alcance léxico (sombra de variables)") {
    assertEqualsDouble(valor("let x = 2 in let x = x + 1 in x * 10".calcular), 30.0, 1e-9)
    assertEqualsDouble(valor("(let x = 2 in x) + x".calcularCon("x" -> 100.0)), 102.0, 1e-9)
  }

  // ---- casos erróneos ----

  test("división y módulo por cero") {
    assertEquals("1 / 0".calcular, Left(ErrorEval.DivisionPorCero))
    assertEquals("5 % (2 - 2)".calcular, Left(ErrorEval.DivisionPorCero))
  }

  test("variable no definida") {
    assertEquals("x + 1".calcular, Left(ErrorEval.VariableNoDefinida("x")))
  }

  test("función desconocida y aridad incorrecta") {
    assertEquals("foo(1)".calcular, Left(ErrorEval.FuncionDesconocida("foo")))
    assertEquals("max(1)".calcular, Left(ErrorEval.Aridad("max", 2, 1)))
  }

  test("errores de dominio") {
    assert("sqrt(-1)".calcular.isLeft)
    assert("ln(0)".calcular.isLeft)
    assert("(-8) ^ 0.5".calcular.isLeft) // NaN
    assert("10 ^ 400".calcular.isLeft)   // infinito
  }

  test("un error de sintaxis se propaga como Left") {
    assert("1 + ".calcular.isLeft)
  }

  // ---- simplificador ----

  test("plegado de constantes y simplificaciones algebraicas") {
    assertEquals("2 * 3 + x".simplificado, Right(Bin(Op.Suma, Num(6), Var("x"))))
    assertEquals("(x + 0) * 1".simplificado, Right(Var("x")))
    assertEquals("x * 0".simplificado, Right(Num(0)))
    assertEquals("--x".simplificado, Right(Var("x")))
  }

  test("el simplificador no pliega una división por cero") {
    assertEquals("1 / 0".simplificado, Right(Bin(Op.Div, Num(1), Num(0))))
  }

  test("simplificar no cambia el resultado") {
    val textos = List("2 * 3 + x", "(x + 0) * 1 - 4 / 2", "x ^ 1 + 0 * y", "let a = 1 + 1 in a * x")
    val env = Map("x" -> 7.0, "y" -> 3.0)
    textos.foreach { t =>
      val Right(ast) = t.ast: @unchecked
      assertEquals(Evaluador.evaluar(Simplificador.simplificar(ast), env), Evaluador.evaluar(ast, env), t)
    }
  }
