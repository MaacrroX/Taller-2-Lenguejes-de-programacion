package calc.eval

import calc.ast.{Expr, Op}
import calc.ast.Expr.*

/** Errores en tiempo de evaluación (semánticos, no de sintaxis). */
enum ErrorEval:
  case VariableNoDefinida(nombre: String)
  case DivisionPorCero
  case FuncionDesconocida(nombre: String)
  case Aridad(funcion: String, esperado: Int, recibido: Int)
  case Dominio(mensaje: String)

/** Intérprete del AST. Es puro: devuelve Either en vez de lanzar excepciones. */
object Evaluador:
  type Entorno   = Map[String, Double]
  type Resultado = Either[ErrorEval, Double]

  val constantes: Entorno = Map("pi" -> math.Pi, "e" -> math.E)

  private def fn(aridad: Int)(impl: List[Double] => Resultado): (Int, List[Double] => Resultado) =
    (aridad, impl)

  private def f1(f: Double => Double): (Int, List[Double] => Resultado) =
    fn(1)(xs => Right(f(xs.head)))

  private val funciones: Map[String, (Int, List[Double] => Resultado)] = Map(
    "sqrt" -> fn(1) { xs =>
      if xs.head < 0 then Left(ErrorEval.Dominio("sqrt de un número negativo"))
      else Right(math.sqrt(xs.head))
    },
    "ln" -> fn(1) { xs =>
      if xs.head <= 0 then Left(ErrorEval.Dominio("ln de un número no positivo"))
      else Right(math.log(xs.head))
    },
    "abs"   -> f1(math.abs),
    "sin"   -> f1(math.sin),
    "cos"   -> f1(math.cos),
    "round" -> f1(x => math.round(x).toDouble),
    "max"   -> fn(2)(xs => Right(math.max(xs(0), xs(1)))),
    "min"   -> fn(2)(xs => Right(math.min(xs(0), xs(1))))
  )

  def nombresFunciones: Set[String] = funciones.keySet

  /** Aplica un operador binario a dos valores ya evaluados. */
  def aplicar(op: Op, x: Double, y: Double): Resultado =
    val r: Resultado = op match
      case Op.Suma  => Right(x + y)
      case Op.Resta => Right(x - y)
      case Op.Mult  => Right(x * y)
      case Op.Div   => if y == 0 then Left(ErrorEval.DivisionPorCero) else Right(x / y)
      case Op.Mod   => if y == 0 then Left(ErrorEval.DivisionPorCero) else Right(x % y)
      case Op.Pot   => Right(math.pow(x, y))
    r.flatMap(v =>
      if v.isNaN || v.isInfinite then Left(ErrorEval.Dominio(s"resultado no finito en ${op.simbolo}"))
      else Right(v)
    )

  /** Convierte List[Either[E, A]] en Either[E, List[A]] (se detiene en el primer error). */
  private def secuencia(xs: List[Resultado]): Either[ErrorEval, List[Double]] =
    xs.foldRight[Either[ErrorEval, List[Double]]](Right(Nil)) { (r, acc) =>
      for v <- r; vs <- acc yield v :: vs
    }

  def evaluar(e: Expr, env: Entorno = Map.empty): Resultado = e match
    case Num(v) => Right(v)
    case Var(n) =>
      env.get(n).orElse(constantes.get(n)).toRight(ErrorEval.VariableNoDefinida(n))
    case Neg(x) => evaluar(x, env).map(v => -v)
    case Bin(op, a, b) =>
      for
        x <- evaluar(a, env)
        y <- evaluar(b, env)
        r <- aplicar(op, x, y)
      yield r
    case Llamada(f, args) =>
      funciones.get(f) match
        case None => Left(ErrorEval.FuncionDesconocida(f))
        case Some((aridad, impl)) =>
          if args.length != aridad then Left(ErrorEval.Aridad(f, aridad, args.length))
          else secuencia(args.map(a => evaluar(a, env))).flatMap(impl)
    case Let(n, v, cuerpo) =>
      evaluar(v, env).flatMap(x => evaluar(cuerpo, env + (n -> x)))

/** Optimizador sobre el AST: plegado de constantes y simplificaciones algebraicas.
  * Muestra cómo se transforma el árbol antes de evaluarlo (fase "entre" parser y evaluación).
  */
object Simplificador:
  def simplificar(e: Expr): Expr = e match
    case Num(_) | Var(_) => e
    case Neg(x) =>
      simplificar(x) match
        case Num(v) => Num(-v)
        case Neg(y) => y
        case y      => Neg(y)
    case Llamada(f, args) => Llamada(f, args.map(simplificar))
    case Let(n, v, c)     => Let(n, simplificar(v), simplificar(c))
    case Bin(op, a, b) =>
      (op, simplificar(a), simplificar(b)) match
        // plegado de constantes (solo si no produce error, ej. división por cero)
        case (_, Num(x), Num(y)) if Evaluador.aplicar(op, x, y).isRight =>
          Num(Evaluador.aplicar(op, x, y).toOption.get)
        case (Op.Suma, x, Num(0.0))  => x
        case (Op.Suma, Num(0.0), y)  => y
        case (Op.Resta, x, Num(0.0)) => x
        case (Op.Mult, x, Num(1.0))  => x
        case (Op.Mult, Num(1.0), y)  => y
        case (Op.Mult, _, Num(0.0))  => Num(0.0)
        case (Op.Mult, Num(0.0), _)  => Num(0.0)
        case (Op.Div, x, Num(1.0))   => x
        case (Op.Pot, x, Num(1.0))   => x
        case (Op.Pot, _, Num(0.0))   => Num(1.0)
        case (o, x, y)               => Bin(o, x, y)
