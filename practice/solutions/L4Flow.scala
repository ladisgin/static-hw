package homework

import tip.analysis.{BackwardDependencies, FlowSensitiveAnalysis, ForwardDependencies}
import tip.ast._
import tip.ast.AstNodeData._
import tip.ast.AstOps._
import tip.cfg._
import tip.lattices.MapLattice
import tip.solvers.SimpleWorklistFixpointSolver

abstract class SetAnalysis[A](cfg: IntraproceduralProgramCfg, after: Boolean)
    extends FlowSensitiveAnalysis(after) with SimpleWorklistFixpointSolver[CfgNode] {
  NoPointers.assertContainsProgram(cfg.prog)
  NoRecords.assertContainsProgram(cfg.prog)

  val domain: Set[CfgNode] = cfg.nodes
  val lattice = new MapLattice[CfgNode, PowersetLattice[A]](new PowersetLattice[A])
}

// 1. Как реализовать анализ живых переменных?
class LiveVarsAnalysis(cfg: IntraproceduralProgramCfg)(implicit declarations: DeclarationData)
    extends SetAnalysis[ADeclaration](cfg, after = false) with BackwardDependencies {

  private def uses(e: AExpr): Set[ADeclaration] = e.appearingIds -- cfg.prog.funs

  // Идём назад. Что понадобится до этой команды?
  def transfer(node: CfgNode, out: Set[ADeclaration]): Set[ADeclaration] = node.data match {
    case AAssignStmt(id: AIdentifier, rhs, _) => (out - id.declaration) ++ uses(rhs)
    case vars: AVarStmt => out -- vars.declIds
    case cond: AExpr => out ++ uses(cond)
    case ret: AReturnStmt => uses(ret.exp)
    case err: AErrorStmt => uses(err.exp)
    case print: AOutputStmt => out ++ uses(print.exp)
    case _ => out
  }
}

// 2. Как реализовать анализ достигающих определений?
case class Definition(variable: ADeclaration, site: AstNode) {
  override def toString: String = site.toString
}

class ReachingDefinitionsAnalysis(cfg: IntraproceduralProgramCfg)(implicit declarations: DeclarationData)
    extends SetAnalysis[Definition](cfg, after = true) with ForwardDependencies {

  private def initial(ids: List[AIdentifierDeclaration]): Set[Definition] =
    ids.map(id => Definition(id, id)).toSet

  // Идём вперёд. Какие определения остаются после команды?
  def transfer(node: CfgNode, in: Set[Definition]): Set[Definition] = node.data match {
    case f: AFunDeclaration if node == cfg.funEntries(f) => initial(f.params)
    case vars: AVarStmt => in ++ initial(vars.declIds)
    case _: AErrorStmt => Set.empty
    case assign @ AAssignStmt(x: AIdentifier, _, _) if in.nonEmpty =>
      val otherVars = in.filterNot(_.variable == x.declaration)
      otherVars + Definition(x.declaration, assign)
    case _ => in
  }
}
