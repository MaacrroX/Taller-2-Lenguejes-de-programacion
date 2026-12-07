package calc.parser

import scala.util.parsing.combinator.RegexParsers
import calc.ast.{Expr, Op}
import calc.ast.Expr.*

/** Error de sintaxis con la columna (1-based) donde falló el análisis. */
final case class ErrorSintaxis(mensaje: String, columna: Int)

/** Parser de expresiones construido con combinadores (scala-parser-combinators).
  *
  * Cada método corresponde a una regla de la gramática (ver [[calc.ast.Expr]]).
  * La precedencia de operadores queda codificada en la jerarquía de reglas:
  * suma -> mult -> unario -> potencia -> primario.
  * RegexParsers además hace de "lexer": salta espacios y reconoce tokens con regex.
  */
object ExprParser extends RegexParsers:

  private val reservadas = Set("let", "in")

  /** Palabra clave completa (evita que "let" calce con el prefijo de "letra"). */
  private def kw(k: String): Parser[String] = s"$k\\b".r

  def numero: Parser[Expr] =
    """\d+(\.\d+)?""".r ^^ (s => Num(s.toDouble))

  def identificador: Parser[String] =
    """[a-zA-Z_][a-zA-Z0-9_]*""".r.filter(id => !reservadas.contains(id))

  def expr: Parser[Expr] = let | suma

  def let: Parser[Expr] =
    kw("let") ~> identificador ~ ("=" ~> expr) ~ (kw("in") ~> expr) ^^ {
      case nombre ~ valor ~ cuerpo => Let(nombre, valor, cuerpo)
    }

  def suma: Parser[Expr] =
    mult ~ rep(("+" | "-") ~ mult) ^^ { case primero ~ resto =>
      resto.foldLeft(primero) {
        case (acc, "+" ~ e) => Bin(Op.Suma, acc, e)
        case (acc, _ ~ e)   => Bin(Op.Resta, acc, e)
      }
    }

  def mult: Parser[Expr] =
    unario ~ rep(("*" | "/" | "%") ~ unario) ^^ { case primero ~ resto =>
      resto.foldLeft(primero) {
        case (acc, "*" ~ e) => Bin(Op.Mult, acc, e)
        case (acc, "/" ~ e) => Bin(Op.Div, acc, e)
        case (acc, _ ~ e)   => Bin(Op.Mod, acc, e)
      }
    }

  def unario: Parser[Expr] =
    ("-" ~> unario ^^ (e => Neg(e))) | potencia

  // "^" es asociativo a la derecha: 2^3^2 = 2^(3^2)
  def potencia: Parser[Expr] =
    primario ~ opt("^" ~> unario) ^^ {
      case base ~ Some(exp) => Bin(Op.Pot, base, exp)
      case base ~ None      => base
    }

  def primario: Parser[Expr] =
    numero | llamada | variable | ("(" ~> expr <~ ")")

  def llamada: Parser[Expr] =
    identificador ~ ("(" ~> repsep(expr, ",") <~ ")") ^^ { case f ~ args =>
      Llamada(f, args)
    }

  def variable: Parser[Expr] = identificador ^^ (n => Var(n))

  /** Punto de entrada: analiza toda la entrada o devuelve un error de sintaxis. */
  def parsear(entrada: String): Either[ErrorSintaxis, Expr] =
    val resultado = parseAll(expr, entrada)
    resultado match
      case fallo: NoSuccess => Left(ErrorSintaxis(fallo.msg, fallo.next.pos.column))
      case _                => Right(resultado.get)
