package calc.ast

/** Operadores binarios con su símbolo y precedencia (mayor número = liga más fuerte). */
enum Op(val simbolo: String, val precedencia: Int):
  case Suma  extends Op("+", 1)
  case Resta extends Op("-", 1)
  case Mult  extends Op("*", 2)
  case Div   extends Op("/", 2)
  case Mod   extends Op("%", 2)
  case Pot   extends Op("^", 3) // asociativo a la derecha

/** Árbol de sintaxis abstracta (AST) del lenguaje de la calculadora.
  *
  * Gramática (EBNF):
  * {{{
  * expr     ::= let | suma
  * let      ::= "let" ident "=" expr "in" expr
  * suma     ::= mult { ("+" | "-") mult }
  * mult     ::= unario { ("*" | "/" | "%") unario }
  * unario   ::= "-" unario | potencia
  * potencia ::= primario [ "^" unario ]
  * primario ::= numero | ident "(" [ expr { "," expr } ] ")" | ident | "(" expr ")"
  * }}}
  */
enum Expr:
  case Num(valor: Double)
  case Var(nombre: String)
  case Neg(e: Expr)
  case Bin(op: Op, izq: Expr, der: Expr)
  case Llamada(funcion: String, args: List[Expr])
  case Let(nombre: String, valor: Expr, cuerpo: Expr)

object ArbolAST:
  /** Dibuja el AST como árbol de texto (útil para capturas y para el informe). */
  def dibujar(e: Expr): String =
    val sb = StringBuilder()
    def etiqueta(x: Expr): String = x match
      case Expr.Num(v)        => s"Num($v)"
      case Expr.Var(n)        => s"Var($n)"
      case Expr.Neg(_)        => "Neg"
      case Expr.Bin(op, _, _) => s"Bin(${op.simbolo})"
      case Expr.Llamada(f, _) => s"Llamada($f)"
      case Expr.Let(n, _, _)  => s"Let($n)"
    def hijos(x: Expr): List[Expr] = x match
      case Expr.Num(_) | Expr.Var(_) => Nil
      case Expr.Neg(a)               => List(a)
      case Expr.Bin(_, a, b)         => List(a, b)
      case Expr.Llamada(_, as)       => as
      case Expr.Let(_, v, c)         => List(v, c)
    def go(x: Expr, prefijo: String, ultimo: Boolean, raiz: Boolean): Unit =
      val conector = if raiz then "" else if ultimo then "`-- " else "|-- "
      sb.append(prefijo).append(conector).append(etiqueta(x)).append('\n')
      val nuevoPrefijo = if raiz then "" else prefijo + (if ultimo then "    " else "|   ")
      val hs = hijos(x)
      hs.zipWithIndex.foreach((h, i) => go(h, nuevoPrefijo, i == hs.length - 1, false))
    go(e, "", true, true)
    sb.toString
