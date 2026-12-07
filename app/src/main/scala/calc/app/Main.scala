package calc.app

import scala.io.StdIn
import scala.language.implicitConversions
import calc.ErrorCalc
import calc.ast.ArbolAST
import calc.dsl.Sintaxis.*
import calc.dsl.Sintaxis.given
import calc.macros.expr
import calc.typeclass.renderizar

/** REPL de la calculadora. Ejecutar con: sbt "app/run"  (o "app/run demo") */
@main def calculadora(args: String*): Unit =
  if args.headOption.contains("demo") then demo()
  else repl()

private def repl(): Unit =
  println("""Calculadora DSL - Scala 3 (escribe :ayuda para ver los comandos)""")
  var entorno = Map.empty[String, Double]
  var seguir  = true
  while seguir do
    print("calc> ")
    val linea = StdIn.readLine()
    if linea == null then seguir = false
    else
      linea.trim match
        case "" => ()
        case Comando("salir", _) => seguir = false
        case Comando("ayuda", _) => println(ayuda)
        case Comando("vars", _) =>
          if entorno.isEmpty then println("(sin variables)")
          else entorno.toList.sortBy(_._1).foreach((k, v) => println(s"  $k = ${v.renderizar}"))
        case Comando("ast", texto) =>
          texto.ast match
            case Right(e)  => print(ArbolAST.dibujar(e))
            case Left(err) => println(err.renderizar)
        case Comando("simp", texto) =>
          texto.simplificado match
            case Right(e)  => println(e.renderizar)
            case Left(err) => println(err.renderizar)
        case Comando(otro, _) => println(s"Comando desconocido: :$otro")
        case Asignacion(nombre, texto) =>
          texto.calcularEn(entorno) match
            case Right(v) =>
              entorno = entorno + (nombre -> v)
              println(s"$nombre = ${v.renderizar}")
            case Left(err) => println(err.renderizar)
        case texto =>
          val r: Either[ErrorCalc, Double] = texto.calcularEn(entorno)
          println(r.renderizar)
  println("¡Hasta luego!")

private val ayuda =
  """Comandos:
    |  <expresión>          evalúa, ej: 2 * (3 + 4) ^ 2
    |  <nombre> = <expr>    guarda una variable, ej: iva = 0.19
    |  :ast <expr>          muestra el árbol sintáctico (AST)
    |  :simp <expr>         muestra la expresión simplificada
    |  :vars                lista las variables definidas
    |  :salir               termina
    |Funciones: sqrt, ln, abs, sin, cos, round, max(a,b), min(a,b). Constantes: pi, e
    |Sintaxis extra: let x = 3 in x * x""".stripMargin

/** Recorrido por todas las técnicas, pensado para sacar capturas para el informe. */
private def demo(): Unit =
  def titulo(t: String): Unit = println(s"\n=== $t ===")

  titulo("1. Métodos de extensión sobre String")
  def fila(codigo: String, r: Either[ErrorCalc, Double]): Unit =
    println(f"  $codigo%-38s -> ${r.renderizar}")
  fila("\"2 * (3 + 4)\".calcular", "2 * (3 + 4)".calcular)
  fila("\"x ^ 2 + 1\".calcularCon(\"x\" -> 3.0)", "x ^ 2 + 1".calcularCon("x" -> 3.0))
  fila("\"1 / 0\".calcular", "1 / 0".calcular)
  fila("\"2 * (3 +\".calcular", "2 * (3 +".calcular)

  titulo("2. DSL interno: operadores sobrecargados construyen el AST")
  val x = v("x")
  val formula = sqrt(x * x + 16) / 2
  println(s"val formula = sqrt(x * x + 16) / 2")
  println(s"formula.renderizar       -> ${formula.renderizar}")
  println(s"formula.evaluar(x -> 3)  -> ${formula.evaluar("x" -> 3.0).renderizar}")
  print(ArbolAST.dibujar(formula))

  titulo("3. Bloque de configuración (funciones de contexto)")
  val s = sesion {
    "neto" vale "1000"
    "iva" vale "0.19"
    "total" vale "neto * (1 + iva)"
    "malo" vale "total / (iva - 0.19)"
  }
  s.valores.toList.sortBy(_._1).foreach((k, v) => println(s"  $k = ${v.renderizar}"))
  s.fallos.foreach((k, err) => println(s"  [fallo] $k: ${err.renderizar}"))

  titulo("4. Extractores (pattern matching sobre texto)")
  List("total = x * 2", ":ast 1 + 2", "1 + 2").foreach { linea =>
    val clasificacion = linea match
      case Comando(c, a)    => s"Comando($c, $a)"
      case Asignacion(n, e) => s"Asignacion($n, $e)"
      case otra             => s"Expresión($otra)"
    println(s"  '$linea' -> $clasificacion")
  }

  titulo("5. Parser combinators: texto -> AST")
  val texto = "let a = 2 in a * (b + 1) ^ 2"
  println(s"  $texto")
  texto.ast.foreach(e => print(ArbolAST.dibujar(e)))

  titulo("6. Simplificador sobre el AST")
  List("2 * 3 + x * 1", "(y + 0) * (4 - 4)", "--z ^ 1").foreach { t =>
    println(s"  $t  ==>  ${t.simplificado.map(_.renderizar).getOrElse("error")}")
  }

  titulo("7. Macro: expr\"...\" se valida y se construye al COMPILAR")
  val compilado = expr"max(x, 10) - 2 ^ 3"
  println(s"""  expr"max(x, 10) - 2 ^ 3"  -> ${compilado.renderizar}""")
  println(s"  evaluado con x = 20        -> ${compilado.evaluar("x" -> 20.0).renderizar}")
  println("""  (si escribes expr"max(x, " el proyecto NO compila)""")
