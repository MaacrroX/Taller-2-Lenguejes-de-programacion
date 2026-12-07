package calc.macros

import scala.quoted.*
import calc.ast.{Op, Expr as AST}
import calc.parser.ExprParser

/** Interpolador `expr"..."` validado en TIEMPO DE COMPILACIÓN (macro de Scala 3).
  *
  * {{{
  * val e = expr"2 * (x + 1)"   // compila: el AST ya viene construido en el bytecode
  * val f = expr"2 * (x + "     // NO compila: error de sintaxis detectado por el compilador
  * }}}
  *
  * La macro ejecuta el parser durante la compilación y, si la expresión es
  * válida, genera directamente el código que construye el AST (no hay parsing
  * en tiempo de ejecución).
  */
extension (inline sc: StringContext)
  transparent inline def expr(inline args: Any*): AST = ${ ExprMacro.impl('sc, 'args) }

object ExprMacro:

  /** Cómo "levantar" un Op (valor en el compilador) a código Scala. */
  given ToExpr[Op] with
    def apply(op: Op)(using Quotes): Expr[Op] = op match
      case Op.Suma  => '{ Op.Suma }
      case Op.Resta => '{ Op.Resta }
      case Op.Mult  => '{ Op.Mult }
      case Op.Div   => '{ Op.Div }
      case Op.Mod   => '{ Op.Mod }
      case Op.Pot   => '{ Op.Pot }

  /** Cómo "levantar" un AST completo a código Scala que lo reconstruye. */
  given ToExpr[AST] with
    def apply(e: AST)(using Quotes): Expr[AST] = e match
      case AST.Num(v)           => '{ AST.Num(${ Expr(v) }) }
      case AST.Var(n)           => '{ AST.Var(${ Expr(n) }) }
      case AST.Neg(x)           => '{ AST.Neg(${ apply(x) }) }
      case AST.Bin(op, a, b)    => '{ AST.Bin(${ Expr(op) }, ${ apply(a) }, ${ apply(b) }) }
      case AST.Llamada(f, args) => '{ AST.Llamada(${ Expr(f) }, ${ Expr.ofList(args.map(a => apply(a))) }) }
      case AST.Let(n, v, c)     => '{ AST.Let(${ Expr(n) }, ${ apply(v) }, ${ apply(c) }) }

  def impl(sc: Expr[StringContext], args: Expr[Seq[Any]])(using Quotes): Expr[AST] =
    import quotes.reflect.report
    sc match
      case '{ StringContext(${ Varargs(partes) }*) } =>
        if partes.length != 1 then
          report.errorAndAbort("expr\"...\" no admite interpolación con $; usa variables del lenguaje (x, y, ...)")
        val texto = partes.head.valueOrAbort
        ExprParser.parsear(texto) match
          case Left(err) =>
            report.errorAndAbort(
              s"Expresión inválida en tiempo de compilación (columna ${err.columna}): ${err.mensaje}"
            )
          case Right(ast) => Expr(ast)
      case _ =>
        report.errorAndAbort("expr\"...\" requiere un literal de texto")
