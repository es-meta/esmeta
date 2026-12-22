package esmeta.interpreter

import esmeta.ESMetaTest
import esmeta.cfgBuilder.*
import esmeta.ir.*
import esmeta.state.*
import esmeta.util.ManualInfo

/** test for IR interpreter with a CFG */
trait InterpreterTest extends ESMetaTest {
  def category: String = "interpreter"
}
object InterpreterTest {
  // handle interpreter test
  def interp(st: State): State = Interpreter(st)
  def interpFile(filename: String): State =
    val funcs = Program.fromFile(filename).funcs ++ auxFuncs
    interp(State(CFGBuilder(Program(funcs))))

  // predefined auxiliary functions (e.g., `__CONTAINS__`)
  lazy val auxFuncs: List[Func] =
    ManualInfo.funcFiles.map(Func.fromFile).filter(_.kind == FuncKind.Aux)
}
