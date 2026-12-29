package homework

import tip.analysis.{SignAnalysis, ValueAnalysisMisc}
import tip.ast._
import tip.ast.AstNodeData.DeclarationData
import tip.cfg._
import tip.lattices.Lattice
import tip.util.TipProgramException

// 1. Как реализовать функцию переноса localTransfer для анализа знаков?
// Для знаков и интервалов меняется только способ вычисления выражений.
trait NumericTransfer extends ValueAnalysisMisc {
  NoPointers.assertContainsProgram(cfg.prog)
  NoCalls.assertContainsProgram(cfg.prog)
  NoRecords.assertContainsProgram(cfg.prog)

  override def localTransfer(node: CfgNode, in: statelattice.Element): statelattice.Element =
    node.data match {
      case f: AFunDeclaration if node == cfg.funEntries(f) => in ++ f.params.map(_ -> valuelattice.top)
      case vars: AVarStmt => in ++ vars.declIds.map(_ -> valuelattice.top)
      case AAssignStmt(x: AIdentifier, e, _) => in.updated(declData(x), eval(e, in))
      case _ => in
    }

  override def eval(e: AExpr, in: statelattice.Element)(implicit declData: DeclarationData): valuelattice.Element =
    e match {
      case _: ANumber | _: AInput | _: ABinaryOp => super.eval(e, in)
      case x: AIdentifier if !declData(x).isInstanceOf[AFunDeclaration] => in(declData(x))
      case _ => throw new TipProgramException(s"Expected a numeric expression, found $e")
    }
}

class Signs(cfg: IntraproceduralProgramCfg)(implicit declarations: DeclarationData)
    extends SignAnalysis.Intraprocedural.WorklistSolver(cfg) with NumericTransfer

// 2. Как реализовать решётку подмножеств PowersetLattice с порядком по включению?
class PowersetLattice[A] extends Lattice {
  type Element = Set[A]
  val bottom: Element = Set.empty
  def lub(x: Element, y: Element): Element = x union y
}
