package calc.typeclass

import calc.ErrorCalc
import calc.ast.{Expr, Op}
import calc.ast.Expr.*
import calc.eval.ErrorEval
import calc.parser.ErrorSintaxis

/** Type class: "A se puede mostrar como texto".
  *
  * Es sobrecarga segura y modular: `renderizar` solo compila para tipos
  * que tengan una instancia `given Mostrable[A]`. Si no existe, el error
  * aparece en tiempo de compilación, no en ejecución.
  */
trait Mostrable[A]:
  def mostrar(a: A): String

object Mostrable:
  def apply[A](using m: Mostrable[A]): Mostrable[A] = m

  private def formatear(d: Double): String =
    if d.isWhole && math.abs(d) < 1e15 then d.toLong.toString
    else BigDecimal(d).bigDecimal.stripTrailingZeros.toPlainString

  given Mostrable[Double] with
    def mostrar(d: Double): String = formatear(d)

  /** Imprime el AST como texto con el mínimo de paréntesis necesarios. */
  given Mostrable[Expr] with
    def mostrar(e: Expr): String = conPrecedencia(e, 0)

    private def conPrecedencia(e: Expr, precPadre: Int): String = e match
      case Num(v) if v < 0 && precPadre > 0 => s"(${formatear(v)})"
      case Num(v)                           => formatear(v)
      case Var(n)                           => n
      case Neg(x) =>
        // el "-" unario liga menos que "^": a la izquierda de "^" necesita paréntesis
        val s = "-" + conPrecedencia(x, 4)
        if precPadre >= 4 then s"($s)" else s
      case Bin(op, a, b) =>
        // "^" asocia a la derecha; el resto a la izquierda
        val (pIzq, pDer) =
          if op == Op.Pot then (op.precedencia + 1, op.precedencia)
          else (op.precedencia, op.precedencia + 1)
        val s = s"${conPrecedencia(a, pIzq)} ${op.simbolo} ${conPrecedencia(b, pDer)}"
        if op.precedencia < precPadre then s"($s)" else s
      case Llamada(f, args) => s"$f(${args.map(conPrecedencia(_, 0)).mkString(", ")})"
      case Let(n, v, c) =>
        val s = s"let $n = ${conPrecedencia(v, 0)} in ${conPrecedencia(c, 0)}"
        if precPadre > 0 then s"($s)" else s

  given Mostrable[ErrorCalc] with
    def mostrar(e: ErrorCalc): String = e match
      case ErrorSintaxis(msg, col)                 => s"Error de sintaxis (columna $col): $msg"
      case ErrorEval.VariableNoDefinida(n)         => s"Variable no definida: $n"
      case ErrorEval.DivisionPorCero               => "División por cero"
      case ErrorEval.FuncionDesconocida(f)         => s"Función desconocida: $f"
      case ErrorEval.Aridad(f, esperado, recibido) =>
        s"La función $f espera $esperado argumento(s) y recibió $recibido"
      case ErrorEval.Dominio(msg) => s"Error de dominio: $msg"

  /** Instancia derivada: si sé mostrar E y A, sé mostrar Either[E, A]. */
  given [E, A](using me: Mostrable[E], ma: Mostrable[A]): Mostrable[Either[E, A]] with
    def mostrar(r: Either[E, A]): String = r.fold(me.mostrar, ma.mostrar)

/** Sintaxis de extensión: `valor.renderizar` para cualquier A con instancia Mostrable. */
extension [A](valor: A)
  def renderizar(using m: Mostrable[A]): String = m.mostrar(valor)
