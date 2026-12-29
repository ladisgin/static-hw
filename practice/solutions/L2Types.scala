package homework

import tip.ast._
import tip.ast.AstNodeData.DeclarationData
import tip.solvers.Term
import tip.types._

// 1. Как реализовать вывод типов в TypeAnalysis с помощью сопоставления с образцом?
class TypeAnalysis(program: AProgram)(implicit declarations: DeclarationData)
    extends tip.analysis.TypeAnalysis(program) {
  import solver.unify

  private def integer(e: AstNode): Unit = unify(e, IntType())

  private def recordWith(field: String, value: Term[Type]): RecordType =
    RecordType(allFieldNames.map(name => if (name == field) value else FreshVarType()))

  override def visit(node: AstNode, arg: Unit): Unit = {
    node match {
      case _: ANumber | _: AInput => integer(node)
      case s: AIfStmt => integer(s.guard)
      case s: AWhileStmt => integer(s.guard)
      case s: AOutputStmt => integer(s.exp)
      case s: AErrorStmt => integer(s.exp)

      // В TIP сравнение даёт 0 или 1. На равенство можно сравнивать и указатели.
      case ABinaryOp(op, a, b, _) =>
        integer(node)
        unify(a, b)
        if (op != Eqq) integer(a)

      case AAssignStmt(x: AIdentifier, e, _) => unify(x, e)

      // 2. Что произойдёт, если в программе встретится рекурсивный тип?
      // Для *p = p решатель допускает цикл T(p) = &T(p). TipTypeOps.close запишет тип как μα.&α.
      case AAssignStmt(ADerefWrite(p, _), e, _) => unify(p, PointerType(e))
      case AUnaryOp(DerefOp, p, _) => unify(p, PointerType(node))
      case AAlloc(e, _) => unify(node, PointerType(e))
      case AVarRef(x, _) => unify(node, PointerType(x))
      case _: ANull => unify(node, PointerType(FreshVarType()))

      case f: AFunDeclaration =>
        val result = f.stmts.ret.exp
        if (f.name == "main") {
          f.params.foreach(integer)
          integer(result)
        }
        unify(f, FunctionType(f.params, result))
      case ACallFuncExpr(f, args, _) => unify(f, FunctionType(args, node))

      case AAssignStmt(f: ADirectFieldWrite, e, _) => unify(f.id, recordWith(f.field, e))
      case AAssignStmt(f: AIndirectFieldWrite, e, _) => unify(f.exp, PointerType(recordWith(f.field, e)))
      // Для литералов записей и чтения полей правила уже есть в TIP.
      case _: ARecord | _: AFieldAccess => return super.visit(node, arg)
      case _ =>
    }
    visitChildren(node, ())
  }
}
