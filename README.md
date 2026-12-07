# Calculadora DSL en Scala 3

Prototipo del **Taller 2 – Lenguajes de Programación (UCN)**: un lenguaje de dominio
específico (DSL) para expresiones aritméticas que muestra la sobrecarga de sintaxis en Scala 3.

| Técnica del taller | Dónde está |
|---|---|
| Métodos de extensión (ex `implicit class`) | `core/.../dsl/Sintaxis.scala` → `"2 + 3".calcular` |
| DSL interno / sobrecarga de operadores | `Sintaxis.scala` → `x * 2 + 1` construye un AST |
| Bloques de configuración (funciones de orden superior / de contexto) | `Sintaxis.scala` → `sesion { "a" vale "2" }` |
| Pattern matching con extractores | `Sintaxis.scala` → `Asignacion`, `Comando` |
| Parser combinators | `core/.../parser/ExprParser.scala` |
| Type classes | `core/.../typeclass/Mostrable.scala` → `.renderizar` |
| Macro (Scala 3, tiempo de compilación) | `core/.../macros/ExprMacro.scala` → `expr"2 * x"` |
| AST + intérprete + optimizador | `core/.../ast/Expr.scala`, `core/.../eval/Evaluador.scala` |

## Requisitos

- JDK 17 o 21
- [sbt](https://www.scala-sbt.org/download/) 1.10+ (descarga Scala 3.3.4 automáticamente)

## Cómo ejecutar

```bash
sbt test                                          # corre todas las pruebas (MUnit)
sbt "app/runMain calc.app.calculadora"            # REPL interactivo
sbt "app/runMain calc.app.calculadora demo"       # recorrido por todas las técnicas
sbt "app/runMain calc.app.benchmark"              # mide rendimiento y crea benchmark.csv
```

Ejemplo de sesión en el REPL:

```
calc> iva = 0.19
iva = 0.19
calc> 1000 * (1 + iva)
1190
calc> :ast 2 * (x + 1) ^ 2
Bin(*)
|-- Num(2.0)
`-- Bin(^)
    |-- Bin(+)
    |   |-- Var(x)
    |   `-- Num(1.0)
    `-- Num(2.0)
calc> 1 / 0
División por cero
```

## Lenguaje

```
expr     ::= let | suma
let      ::= "let" ident "=" expr "in" expr
suma     ::= mult { ("+" | "-") mult }
mult     ::= unario { ("*" | "/" | "%") unario }
unario   ::= "-" unario | potencia
potencia ::= primario [ "^" unario ]          (asociativo a la derecha)
primario ::= numero | ident "(" args ")" | ident | "(" expr ")"
```

Funciones: `sqrt ln abs sin cos round max min` · Constantes: `pi e`

## Estructura

```
core/   AST, parser, evaluador, DSL, type classes, macro + pruebas
app/    REPL, demo y benchmark (módulo aparte porque usa la macro)
```
