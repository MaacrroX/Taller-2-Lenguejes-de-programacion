package calc.dsl

import scala.language.implicitConversions
import calc.ErrorCalc
import calc.ast.{Expr, Op}
import calc.eval.{Evaluador, Simplificador}
import calc.parser.ExprParser

/** Capa de "sobrecarga sintáctica" del DSL.
  *
  * Reúne las técnicas pedidas en el taller:
  *   1. Métodos de extensión sobre String: `"3 + 4".calcular`
  *   2. Sobrecarga de operadores sobre el AST: `x * 2 + 1` construye un árbol
  *   3. Bloques de configuración con funciones de contexto: `sesion { ... }`
  *   4. Objetos extractores para pattern matching: `case Asignacion(n, e) =>`
  */
object Sintaxis:

  // ---------------------------------------------------------------------------
  // 1. Métodos de extensión sobre String (equivalen a las `implicit class` de Scala 2)
  // ---------------------------------------------------------------------------
  extension (texto: String)
    /** Analiza el texto y devuelve su AST. */
    def ast: Either[ErrorCalc, Expr] = ExprParser.parsear(texto)

    /** Analiza y evalúa en un entorno dado. */
    def calcularEn(env: Map[String, Double]): Either[ErrorCalc, Double] =
      texto.ast.flatMap(e => (Evaluador.evaluar(e, env): Either[ErrorCalc, Double]))

    /** Analiza y evalúa sin variables. */
    def calcular: Either[ErrorCalc, Double] = texto.calcularEn(Map.empty)

    /** Analiza y evalúa con variables: `"x * 2".calcularCon("x" -> 5)`. */
    def calcularCon(vars: (String, Double)*): Either[ErrorCalc, Double] =
      texto.calcularEn(vars.toMap)

    /** Devuelve el AST simplificado (plegado de constantes). */
    def simplificado: Either[ErrorCalc, Expr] = texto.ast.map(Simplificador.simplificar)

  // ---------------------------------------------------------------------------
  // 2. DSL interno: sobrecarga de operadores para construir el AST con código Scala
  // ---------------------------------------------------------------------------
  def num(v: Double): Expr      = Expr.Num(v)
  def v(nombre: String): Expr   = Expr.Var(nombre)
  def sqrt(e: Expr): Expr       = Expr.Llamada("sqrt", List(e))
  def max(a: Expr, b: Expr): Expr = Expr.Llamada("max", List(a, b))

  /** Conversiones implícitas para poder escribir `x * 2` en vez de `x * num(2)`. */
  given Conversion[Int, Expr]    = i => Expr.Num(i.toDouble)
  given Conversion[Double, Expr] = d => Expr.Num(d)

  extension (a: Expr)
    def +(b: Expr): Expr  = Expr.Bin(Op.Suma, a, b)
    def -(b: Expr): Expr  = Expr.Bin(Op.Resta, a, b)
    def *(b: Expr): Expr  = Expr.Bin(Op.Mult, a, b)
    def /(b: Expr): Expr  = Expr.Bin(Op.Div, a, b)
    def %(b: Expr): Expr  = Expr.Bin(Op.Mod, a, b)
    // Scala no tiene "^" como potencia y su precedencia es la más baja de todas;
    // por eso usamos "**", que comparte precedencia con * / %.
    def **(b: Expr): Expr = Expr.Bin(Op.Pot, a, b)
    def unary_- : Expr    = Expr.Neg(a)

    def evaluar(vars: (String, Double)*): Either[ErrorCalc, Double] =
      (Evaluador.evaluar(a, vars.toMap): Either[ErrorCalc, Double])

  // ---------------------------------------------------------------------------
  // 3. Bloques de configuración con funciones de contexto (Scala 3: `?=>`)
  // ---------------------------------------------------------------------------
  final class Sesion:
    private var entorno: Map[String, Double]          = Map.empty
    private var errores: List[(String, ErrorCalc)]    = Nil

    def definir(nombre: String, texto: String): Unit =
      texto.calcularEn(entorno) match
        case Right(valor) => entorno = entorno + (nombre -> valor)
        case Left(err)    => errores = (nombre, err) :: errores

    def apply(nombre: String): Option[Double] = entorno.get(nombre)
    def valores: Map[String, Double]          = entorno
    def fallos: List[(String, ErrorCalc)]     = errores.reverse

  /** `sesion { "a" vale "2"; "b" vale "a * 10" }` */
  def sesion(bloque: Sesion ?=> Unit): Sesion =
    val s = Sesion()
    bloque(using s)
    s

  extension (nombre: String)
    infix def vale(texto: String)(using s: Sesion): Unit = s.definir(nombre, texto)

  // ---------------------------------------------------------------------------
  // 4. Objetos extractores (pattern matching sobre texto)
  // ---------------------------------------------------------------------------
  /** Reconoce líneas de la forma `nombre = expresión`. */
  object Asignacion:
    private val Patron = """\s*([a-zA-Z_][a-zA-Z0-9_]*)\s*=(?!=)\s*(.+)""".r
    def unapply(linea: String): Option[(String, String)] = linea match
      case Patron(nombre, expr) if nombre != "let" => Some((nombre, expr.trim))
      case _                                       => None

  /** Reconoce comandos del REPL de la forma `:comando argumento`. */
  object Comando:
    private val Patron = """\s*:(\w+)\s*(.*)""".r
    def unapply(linea: String): Option[(String, String)] = linea match
      case Patron(cmd, arg) => Some((cmd, arg.trim))
      case _                => None
