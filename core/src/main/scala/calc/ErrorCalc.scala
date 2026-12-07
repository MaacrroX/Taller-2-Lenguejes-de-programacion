package calc

import calc.parser.ErrorSintaxis
import calc.eval.ErrorEval

/** Tipo unión de Scala 3: un error de la calculadora es de sintaxis O de evaluación. */
type ErrorCalc = ErrorSintaxis | ErrorEval
