// Taller 2 - Lenguajes de Programación (UCN)
// Prototipo: DSL de calculadora de expresiones en Scala 3

ThisBuild / scalaVersion := "3.3.4"
ThisBuild / organization := "cl.ucn.lp"
ThisBuild / version      := "1.0.0"
ThisBuild / scalacOptions ++= Seq("-deprecation", "-feature", "-unchecked")

// Módulo "core": AST, parser, evaluador, DSL, type classes y la macro.
lazy val core = project
  .in(file("core"))
  .settings(
    name := "calc-dsl-core",
    libraryDependencies ++= Seq(
      "org.scala-lang.modules" %% "scala-parser-combinators" % "2.4.0",
      "org.scalameta"          %% "munit"                    % "1.0.2" % Test
    )
  )

// Módulo "app": REPL interactivo, demo y benchmark.
// Va en un módulo aparte porque usa la macro, y en Scala 3 una macro
// debe estar compilada antes que el código que la invoca.
lazy val app = project
  .in(file("app"))
  .dependsOn(core)
  .settings(
    name := "calc-dsl-app",
    // Sin fork: el programa escribe directo a la consola (sin prefijos [info]
    // y con la codificación de la terminal, para que se vean tildes y símbolos).
    run / fork := false
  )

lazy val root = project
  .in(file("."))
  .aggregate(core, app)
  .settings(name := "calc-dsl", publish / skip := true)
