package calc

import scala.language.implicitConversions
import scala.compiletime.testing.typeCheckErrors
import calc.ast.{Expr, Op}
import calc.ast.Expr.*
import calc.dsl.Sintaxis.*
import calc.dsl.Sintaxis.given
import calc.macros.expr
import calc.typeclass.{Mostrable, renderizar}

class DslSuite extends munit.FunSuite:

  // ---- DSL interno: operadores sobrecargados sobre el AST ----

  test("los operadores construyen el AST con la precedencia de Scala") {
    val x = v("x")
    val e = x * 2 + 1
    assertEquals(e, Bin(Op.Suma, Bin(Op.Mult, Var("x"), Num(2)), Num(1)))
    assertEquals(e.evaluar("x" -> 4.0), Right(9.0))
  }

  test("** como potencia y menos unario") {
    val x = v("x")
    assertEquals((-x) ** 2, Bin(Op.Pot, Neg(Var("x")), Num(2)))
    assertEquals(((-x) ** 2).evaluar("x" -> 3.0), Right(9.0))
  }

  test("el DSL interno y el parser de texto producen el mismo AST") {
    val x = v("x")
    val desdeDsl   = sqrt(x * x + 9) / 2
    val desdeTexto = ExprParserHelper.ast("sqrt(x * x + 9) / 2")
    assertEquals(desdeDsl, desdeTexto)
  }

  // ---- bloque de configuración con funciones de contexto ----

  test("sesion { ... } acumula variables en orden") {
    val s = sesion {
      "neto" vale "1000"
      "iva" vale "0.19"
      "total" vale "neto * (1 + iva)"
    }
    assertEqualsDouble(s("total").get, 1190.0, 1e-9)
    assert(s.fallos.isEmpty)
  }

  test("sesion registra los errores sin detenerse") {
    val s = sesion {
      "a" vale "10"
      "b" vale "a / 0"
      "c" vale "a + 1"
    }
    assertEquals(s("c"), Some(11.0))
    assertEquals(s("b"), None)
    assertEquals(s.fallos.map(_._1), List("b"))
  }

  // ---- extractores ----

  test("extractor Asignacion") {
    "total = x * 2" match
      case Asignacion(n, e) => assertEquals((n, e), ("total", "x * 2"))
      case _                => fail("debería reconocer la asignación")
    assert(Asignacion.unapply("1 + 2").isEmpty)
    assert(Asignacion.unapply("let x = 1 in x").isEmpty)
  }

  test("extractor Comando") {
    assertEquals(Comando.unapply(":ast 1 + 2"), Some(("ast", "1 + 2")))
    assertEquals(Comando.unapply("1 + 2"), None)
  }

  // ---- type classes ----

  test("renderizar usa la instancia Mostrable adecuada") {
    val n: Double = 2.5
    assertEquals(n.renderizar, "2.5")
    assertEquals((7.0: Double).renderizar, "7")
    val r: Either[ErrorCalc, Double] = "1 / 0".calcular
    assertEquals(r.renderizar, "División por cero")
    assertEquals(ExprParserHelper.ast("(1+2)*x").renderizar, "(1 + 2) * x")
  }

  test("renderizar NO compila para un tipo sin instancia Mostrable") {
    val errores = typeCheckErrors("""(new java.lang.Object).renderizar""")
    assert(errores.nonEmpty, "se esperaba un error de compilación")
  }

  // ---- macro: validación en tiempo de compilación ----

  test("expr\"...\" construye el AST en compilación") {
    val e = expr"2 * (x + 1)"
    assertEquals(e, Bin(Op.Mult, Num(2), Bin(Op.Suma, Var("x"), Num(1))))
    assertEquals(e.evaluar("x" -> 4.0), Right(10.0))
  }

  test("expr\"...\" con sintaxis inválida es un ERROR DE COMPILACIÓN") {
    val errores = typeCheckErrors("""expr"2 * (x + " """)
    assert(errores.nonEmpty, "se esperaba un error de compilación")
    assert(errores.head.message.contains("Expresión inválida"), errores.head.message)
  }

object ExprParserHelper:
  def ast(t: String): Expr =
    calc.parser.ExprParser.parsear(t).fold(e => throw IllegalArgumentException(e.toString), identity)
