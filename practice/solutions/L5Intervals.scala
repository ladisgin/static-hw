package homework

import tip.analysis.{DeclarationAnalysis, FlowSensitiveAnalysis, ForwardDependencies, IntervalAnalysis}
import tip.ast._
import tip.ast.AstNodeData._
import tip.ast.AstOps._
import tip.cfg._
import tip.lattices.{IntervalLattice, Lattice, MapLattice}
import tip.solvers.SimpleWorklistFixpointSolver
import tip.util.TipProgramException

// 1. Как реализовать расширение интервалов в методе widenInterval?
class Intervals(cfg: IntraproceduralProgramCfg)(implicit declData: DeclarationData)
    extends IntervalAnalysis.Intraprocedural.WorklistSolverWithWidening(cfg)
    with NumericTransfer {
  import IntervalLattice._

  private val thresholds: Set[Num] = cfg.prog.appearingConstants.map(n => IntNum(n.value): Num) + MInf + PInf

  // В TIP сравнение двух Int через вычитание может переполниться.
  private def value(n: Num): Long = n match {
    case MInf => Long.MinValue
    case PInf => Long.MaxValue
    case IntNum(i) => i.toLong
  }

  override def widenInterval(old: Element, next: Element): Element = (old, next) match {
    case (EmptyInterval, _) => next
    case (_, EmptyInterval) => old
    case ((lo, hi), (a, b)) =>
      // До ближайшего порога сдвигаем только ту границу, которая вышла за старый интервал.
      val lower = if (value(a) < value(lo)) max(thresholds.filter(t => value(t) <= value(a))) else lo
      val upper = if (value(b) > value(hi)) min(thresholds.filter(t => value(t) >= value(b))) else hi
      (lower, upper)
  }

  override def eval(e: AExpr, in: statelattice.Element)(implicit declData: DeclarationData): Element = e match {
    case ABinaryOp(op, a, b, _) =>
      val x = eval(a, in)
      val y = eval(b, in)
      if (x == EmptyInterval || y == EmptyInterval) return EmptyInterval
      val result = op match {
        case Plus => plus(x, y)
        case Minus => minus(x, y)
        case Eqq => eqq(x, y)
        // В этой версии TIP у gt перепутаны аргументы.
        case GreatThan => if (value(x._2) <= value(y._1)) num(0) else gt(y, x)
        case Times if x == num(0) || y == num(0) => num(0)
        // На бесконечных границах times может потерять одну из границ произведения.
        case Times => lub(times(x, y), times(y, x))
        case Divide if y._1 == MInf || y._2 == PInf => lub(div(x, y), num(0))
        case Divide => div(x, y)
      }
      // При переходе через границу Int результат может распасться на два интервала.
      if (result != EmptyInterval && value(result._1) > value(result._2)) FullInterval else result
    case _ => super.eval(e, in)
  }

  override def funsub(node: CfgNode, states: lattice.Element): liftedstatelattice.Element = node match {
    case entry: CfgFunEntryNode => liftedstatelattice.lift(localTransfer(entry, statelattice.bottom))
    case _ => super.funsub(node, states)
  }
}

// 2. Как по правилам из теоретической части выбрать размер каждой переменной?
object VariableSizeLattice extends Lattice {
  sealed trait Size { def storage: String = storageType(this) }
  type Element = Size
  case object Empty extends Size
  case object BigInteger extends Size
  case object Unknown extends Size
  case class Bounds(low: Long, high: Long) extends Size {
    def covers(lo: Long, hi: Long): Boolean = low <= lo && hi <= high
    override def toString: String = s"$storage[$low,$high]"
  }

  val bottom: Size = Empty
  override val top: Size = Unknown
  val Bool = Bounds(0, 1)
  val Small = Bounds(0, 127) // пересечение byte и char
  val SignedByte = Bounds(-128, 127)
  val UnsignedChar = Bounds(0, 65535)
  val Integer = Bounds(Int.MinValue, Int.MaxValue)

  // Константу запоминаем точно. Для нескольких значений ищем самый узкий диапазон.
  private val ranges = List(Bool, Small, SignedByte, UnsignedChar, Integer)
  private def cover(lo: Long, hi: Long): Size =
    if (lo == hi && lo.isValidInt) Bounds(lo, hi)
    else ranges.find(_.covers(lo, hi)).getOrElse(BigInteger)

  def lub(x: Size, y: Size): Size = (x, y) match {
    case (Empty, _) => y
    case (_, Empty) => x
    case (Unknown, _) | (_, Unknown) => Unknown
    case (BigInteger, _) | (_, BigInteger) => BigInteger
    case (Bounds(a, b), Bounds(c, d)) => cover(a min c, b max d)
  }

  // Для размеров считаем в Long, чтобы заметить выход за границы int.
  def binary(op: BinaryOperator, x: Size, y: Size): Size = (op, x, y) match {
    case (_, Empty, _) | (_, _, Empty) => Empty
    case (Divide, _, Bounds(0, 0)) => Empty
    case (GreatThan | Eqq, _, _) => Bool
    case (Plus, Bounds(a, b), Bounds(c, d)) => cover(a + c, b + d)
    case (Minus, Bounds(a, b), Bounds(c, d)) => cover(a - d, b - c)
    case (Times, Bounds(a, b), Bounds(c, d)) =>
      val products = List(a * c, a * d, b * c, b * d)
      cover(products.min, products.max)
    case (Divide, Bounds(a, b), Bounds(c, d)) =>
      val divisors = List(c, d, -1L, 1L).filter(n => c <= n && n <= d && n != 0)
      val quotients = for (n <- List(a, b); m <- divisors) yield n / m
      cover(quotients.min, quotients.max)
    case _ => lub(x, y) // any или bigint
  }

  private val types: List[(String, Size)] = List(
    "bool" -> Bool, "byte" -> SignedByte, "char" -> UnsignedChar,
    "int" -> Integer, "bigint" -> BigInteger, "any" -> Unknown
  )
  val targets = types.toMap

  // Берём первый тип, который вмещает все значения переменной.
  private def storageType(value: Size): String =
    if (value == Empty) "unused"
    else types.collectFirst { case (name, size) if leq(value, size) => name }.getOrElse("any")
}

object VariableSizeAnalysis {
  // Парсер TIP читает (byte)(x) как вызов. Проверяем имя аргумента обычным способом.
  def declarations(program: AProgram, allowCasts: Boolean = true): DeclarationData =
    new DeclarationAnalysis(program) {
      override def visit(node: AstNode, env: Map[String, ADeclaration]): Unit = node match {
        case ACallFuncExpr(AIdentifier(name, _), List(arg), _) if VariableSizeLattice.targets.contains(name) && !env.contains(name) =>
          if (!allowCasts) throw new TipProgramException("Run -varsize separately for programs with size casts")
          visit(arg, env)
        case _ => super.visit(node, env)
      }
    }.analyze()
}

class VariableSizeAnalysis(cfg: IntraproceduralProgramCfg)(implicit declData: DeclarationData)
    extends FlowSensitiveAnalysis(true) with SimpleWorklistFixpointSolver[CfgNode] with ForwardDependencies {
  import VariableSizeLattice._

  val domain = cfg.nodes
  val states = new MapLattice[ADeclaration, VariableSizeLattice.type](VariableSizeLattice)
  val lattice = new MapLattice[CfgNode, states.type](states)

  // Если встречается &x, значение x могут изменить через указатель.
  private val addressed = scala.collection.mutable.Set.empty[ADeclaration]
  new DepthFirstAstVisitor[Unit] {
    def visit(node: AstNode, arg: Unit): Unit = node match {
      case AVarRef(id, _) => addressed += id.declaration
      case _ => visitChildren(node, ())
    }
  }.visit(cfg.prog, ())

  private def binding(x: ADeclaration, size: Size): (ADeclaration, Size) =
    x -> (if (addressed(x)) Unknown else size)

  private def eval(e: AExpr, in: states.Element): Size = e match {
    case ANumber(n, _) => Bounds(n, n)
    case _: AInput => Integer
    case x: AIdentifier if x.declaration.isInstanceOf[AFunDeclaration] => Unknown
    case x: AIdentifier => in(x.declaration)
    case ABinaryOp(op, a, b, _) => binary(op, eval(a, in), eval(b, in))
    case ACallFuncExpr(id: AIdentifier, List(arg), _) if !declData.contains(id) =>
      if (eval(arg, in) == Empty) Empty else targets(id.name)
    case _ => Unknown
  }

  def transfer(node: CfgNode, in: states.Element): states.Element = node.data match {
    case f: AFunDeclaration if node == cfg.funEntries(f) =>
      val externalInput = f.name == "main" && !declData.values.exists(_ == f)
      val input = if (externalInput) Integer else Unknown
      in ++ f.params.map(p => binding(p, input))
    case vars: AVarStmt => in ++ vars.declIds.map(x => binding(x, Empty))
    case AAssignStmt(x: AIdentifier, e, _) => in + binding(x.declaration, eval(e, in))
    case _ => in
  }

  def storage(result: lattice.Element): Map[ADeclaration, String] = {
    val allValues = result.values.foldLeft(states.bottom)(states.lub)
    allValues.map { case (x, value) => x -> value.storage }
  }
}
