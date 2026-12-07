package calc.app

import java.nio.file.{Files, Paths}
import calc.eval.Evaluador
import calc.macros.expr
import calc.parser.ExprParser

/** Micro-benchmark simple (System.nanoTime) para la sección de rendimiento del informe.
  * Ejecutar con: sbt "app/runMain calc.app.benchmark"
  * Genera benchmark.csv para graficar en Excel / Sheets.
  *
  * No reemplaza a JMH: los números son orientativos y dependen de la máquina.
  */
@main def benchmark(): Unit =
  val iteraciones = 200_000
  val calentamiento = 50_000
  val texto = "x * 2 + sqrt(x) - 3 ^ 2"

  // A. Scala "nativo": la misma fórmula escrita directamente
  val nativo: Double => Double = x => x * 2 + math.sqrt(x) - math.pow(3, 2)
  // B. AST construido en compilación por la macro, interpretado en ejecución
  val astMacro = expr"x * 2 + sqrt(x) - 3 ^ 2"
  // C. Texto parseado en cada evaluación (peor caso)
  def parsearYEvaluar(x: Double): Double =
    ExprParser.parsear(texto).toOption
      .flatMap(e => Evaluador.evaluar(e, Map("x" -> x)).toOption)
      .getOrElse(Double.NaN)

  var sumidero = 0.0 // evita que la JVM elimine el cálculo
  def medir(nombre: String, n: Int)(f: Int => Double): (String, Double) =
    var i = 0
    while i < calentamiento do { sumidero += f(i); i += 1 }
    val t0 = System.nanoTime()
    i = 0
    while i < n do { sumidero += f(i); i += 1 }
    val nsPorOp = (System.nanoTime() - t0).toDouble / n
    println(f"  $nombre%-40s $nsPorOp%10.1f ns/op")
    (nombre, nsPorOp)

  println(s"Fórmula: $texto   ($iteraciones iteraciones)")
  val resultados = List(
    medir("A. Scala nativo (lambda)", iteraciones)(i => nativo(i.toDouble)),
    medir("B. AST de la macro + intérprete", iteraciones)(i =>
      Evaluador.evaluar(astMacro, Map("x" -> i.toDouble)).getOrElse(0.0)
    ),
    medir("C. Parsear texto + interpretar", iteraciones / 10)(i => parsearYEvaluar(i.toDouble))
  )

  // Tiempo de parsing según el largo de la expresión
  println("\nTiempo de parsing según cantidad de términos:")
  val porLargo = List(1, 5, 10, 25, 50, 100).map { n =>
    val e = List.fill(n)("x * 2").mkString(" + ")
    val (_, ns) = medir(s"parsear $n términos (${e.length} chars)", 5_000)(_ =>
      ExprParser.parsear(e).fold(_ => 0.0, _ => 1.0)
    )
    (n, e.length, ns)
  }

  val csv =
    ("enfoque,ns_por_operacion" :: resultados.map((n, ns) => f"$n,$ns%.1f")) ++
      ("" :: "terminos,caracteres,ns_parseo" :: porLargo.map((n, c, ns) => f"$n,$c,$ns%.1f"))
  Files.writeString(Paths.get("benchmark.csv"), csv.mkString("\n"))
  println(s"\nResultados guardados en benchmark.csv (checksum ${sumidero.toLong})")
