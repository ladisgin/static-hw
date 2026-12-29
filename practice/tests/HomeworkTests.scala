import homework._
import tip.analysis.DeclarationAnalysis
import tip.ast._
import tip.ast.AstNodeData._
import tip.cfg._
import tip.lattices.{IntervalLattice, SignLattice}
import tip.parser.TipParser
import tip.types._
import tip.util.TipProgramException

object HomeworkTests extends App {
  tip.util.Log.defaultLevel = tip.util.Log.Level.Warn

  def types(code: String): TypeData = {
    val program = new TipParser(code).InputLine.run().get
    implicit val declarations: DeclarationData = new DeclarationAnalysis(program).analyze()
    new TypeAnalysis(program).analyze()
  }

  def expectError(message: String)(run: => Any): Unit =
    try {
      run
      sys.error("Expected " + message)
    } catch {
      case e: TipProgramException => assert(e.getMessage.contains(message), e.getMessage)
    }

  val recursive = types("main() { var p; p = alloc null; *p = p; return 0; }")
  assert(recursive.exists {
    case (AIdentifierDeclaration("p", _), Some(RecursiveType(v, PointerType(t)))) => v == t
    case _ => false
  })
  types("id(x) { return x; } main(n) { var r,p; r = {a:n}; p = &r; (*p).a = id(input); return r.a; }")
  types("main() { var x,p; x = 1; p = &x; if (p == null) { output 0; } return *p; }")
  List(
    "main() { var x; x = 0; x = null; return x; }",
    "main() { var r; r = {a:1}; r.b = 2; return 0; }",
    "main(x) { return *x; }",
    "f(x) { return x; } main() { return f(1,2); }"
  ).foreach(code => expectError("Type error:")(types(code)))
  println("L2: OK")

  class Example(code: String, casts: Boolean = false) {
    val program = new TipParser(code).InputLine.run().get
    implicit val declarations: DeclarationData =
      if (casts) VariableSizeAnalysis.declarations(program) else new DeclarationAnalysis(program).analyze()
    val cfg = IntraproceduralProgramCfg.generateFromProgram(program)
    val entryFun = program.mainFunction
    val exit = cfg.funExits(entryFun)
    def variable(name: String): AIdentifierDeclaration =
      (entryFun.params ++ entryFun.stmts.declarations.flatMap(_.declIds)).find(_.name == name).get
    def node(stmt: AstNode): CfgNode = cfg.nodes.find(_.data == stmt).get
  }

  val sets = new PowersetLattice[Int]
  assert(sets.bottom.isEmpty)
  assert(sets.lub(Set(1, 2), Set(2, 3)) == Set(1, 2, 3))
  assert(sets.leq(Set(1), Set(1, 2)) && !sets.leq(Set(2), Set(1)))

  def checkSigns(): Unit = {
    val example = new Example("main(n) { var x,y; x = 3; y = x * -2; if (n) { x = y; } return x; }")
    import example._
    val analysis = new Signs(cfg)
    val signs = analysis.analyze()
    assert(signs(node(entryFun.stmts.declarations.head))(variable("x")) == SignLattice.top)
    assert(signs(exit)(variable("n")) == SignLattice.top)
    assert(signs(exit)(variable("x")) == SignLattice.top)
    assert(signs(exit)(variable("y")) == SignLattice.num(-1))
  }
  checkSigns()
  val pointer = new Example("main() { var p; p = null; return 0; }")
  expectError("numeric expression") {
    new Signs(pointer.cfg)(pointer.declarations).analyze()
  }
  println("L3: OK")

  def checkFlow(): Unit = {
    val example = new Example("""main(n) {
      |  var x,y;
      |  x = 0;
      |  if (n) { x = 1; }
      |  y = x;
      |  while (n) { y = y + 1; }
      |  output y;
      |  x = 5;
      |  return x;
      |}""".stripMargin)
    import example._
    def at(line: Int): CfgNode = cfg.nodes.collectFirst {
      case s: CfgStmtNode if s.data.loc.line == line && s.data.isInstanceOf[AAssignStmt] => s
    }.get
    val x = variable("x")
    val y = variable("y")
    val n = variable("n")
    val live = new LiveVarsAnalysis(cfg).analyze()
    assert(live(at(3)) == Set(n))
    assert(live(at(5)) == Set(x, n))
    assert(live(at(6)) == Set(n, y))
    assert(live(at(8)).isEmpty)
    assert(live(node(entryFun.stmts.ret)) == Set(x))

    val definitions = new ReachingDefinitionsAnalysis(cfg).analyze()
    def lines(node: CfgNode, id: ADeclaration): Set[Int] =
      definitions(node).filter(_.variable == id).map(_.site.loc.line)
    assert(lines(at(3), n) == Set(1))
    assert(lines(at(3), y) == Set(2))
    assert(lines(at(5), x) == Set(3, 4))
    assert(lines(exit, y) == Set(5, 6))
    assert(lines(exit, x) == Set(8))
  }
  checkFlow()
  val aborted = new Example("main(n) { var x; x = 0; if (n) { x = 1; error n; x = 2; } return x; }")
  val atExit = new ReachingDefinitionsAnalysis(aborted.cfg)(aborted.declarations).analyze()(aborted.exit)
  assert(atExit.filter(_.variable == aborted.variable("x")).map(_.site) == Set(aborted.entryFun.stmts.others.head))
  println("L4: OK")

  def checkWidening(): Unit = {
    import IntervalLattice._
    val example = new Example("main() { var x; x = 0; while (input) { x = x + 1; } output 7; return x; }")
    import example._
    val solver = new Intervals(cfg)
    assert(solver.widenInterval(bottom, num(2)) == num(2))
    assert(solver.widenInterval(num(2), bottom) == num(2))
    assert(solver.widenInterval((0, 1), (0, 2)) == (IntNum(0), IntNum(7)))
    assert(solver.widenInterval((0, 7), (1, 3)) == (IntNum(0), IntNum(7)))
    assert(solver.widenInterval((1, 3), (0, 3)) == (IntNum(0), IntNum(3)))
    assert(solver.widenInterval((0, 7), (-1, 8)) == FullInterval)
    assert(solver.widenInterval(num(Int.MaxValue), num(Int.MinValue)) == (MInf, IntNum(Int.MaxValue)))
    def compare(a: Int, b: Int): Element = {
      val loc = Loc(1, 1)
      solver.eval(ABinaryOp(GreatThan, ANumber(a, loc), ANumber(b, loc), loc), solver.statelattice.bottom)
    }
    assert(compare(1, 2) == num(0))
    assert(compare(2, 1) == num(1))
    assert(compare(1, 1) == num(0))
    assert(compare(Int.MaxValue, Int.MinValue) == num(1))
    val result = solver.analyze()
    val state = solver.liftedstatelattice.unlift(result(exit))
    assert(state(variable("x")) == (IntNum(0), PInf))
  }
  checkWidening()

  def checkArithmetic(): Unit = {
    import IntervalLattice._
    def interval(body: String): Element = {
      val example = new Example(s"main() { var x,y; $body return y; }")
      import example._
      val solver = new Intervals(cfg)
      solver.liftedstatelattice.unlift(solver.analyze()(exit))(variable("y"))
    }
    assert(interval("x = input; y = 2 * x;") == FullInterval)
    assert(interval("y = input * 0;") == num(0))
    assert(interval("x = 1; while (input) { x = x + 1; } y = 2 / x;") == (IntNum(0), IntNum(2)))
    assert(interval("y = 2 / 0;") == EmptyInterval)
    // Штатная арифметика TIP работает с 32-битными целыми.
    assert(interval("if (input) { x = 2147483647; } else { x = 0; } y = x + 1;") == FullInterval)
    assert(interval("y = -2147483648 - 1;") == num(Int.MaxValue))
    assert(interval("x = 2147483647 + 1; y = x > 0;") == num(0))
  }
  checkArithmetic()

  def storageFor(code: String): Map[String, String] = {
    val example = new Example(code, casts = true)
    import example._
    val analysis = new VariableSizeAnalysis(cfg)
    analysis.storage(analysis.analyze()).collect { case (id: AIdentifierDeclaration, size) => id.name -> size }
  }

  def checkSizes(): Unit = {
    import VariableSizeLattice._
    val source = scala.io.Source.fromFile("examples/varsize.tip")
    val code = try source.mkString finally source.close()
    assert(storageFor(code) == Map("flag" -> "bool", "x" -> "int", "y" -> "byte", "z" -> "char", "product" -> "bigint"))
    assert(lub(Bounds(5, 5), Bounds(90, 90)) == Small)
    assert(lub(Small, Bounds(200, 200)) == UnsignedChar)
    assert(lub(SignedByte, UnsignedChar) == Integer)
    assert(binary(Divide, Integer, Bounds(0, 0)) == Empty)
    assert(binary(Divide, Integer, SignedByte) == BigInteger)
    assert(binary(Plus, Bounds(Int.MaxValue, Int.MaxValue), Bounds(1, 1)) == BigInteger)
    assert(storageFor("main() { var x,p; x = 1; p = &x; *p = 200; return x; }")("x") == "any")
    assert(storageFor("main() { var r,x; r = {a:1}; x = (byte)(r.a); return x; }")("x") == "byte")
    assert(storageFor("main() { var x; x = 200; x = 1; return x; }")("x") == "char")
    assert(storageFor("main() { var x; x = (byte)(-1); return x; }")("x") == "byte")
    assert(storageFor("main() { var x; x = (char)((byte)(input) + 1); return x; }")("x") == "char")
    assert(storageFor("byte(n) { return n; } main() { var x; x = byte(200); return x; }")("x") == "any")
    assert(storageFor("main() { var byte,x; byte = 200; x = (byte) - 1; return x; }")("x") == "char")
    assert(storageFor("main() { var x; x = 0; while (input) { x = x + 1; } return x; }")("x") == "bigint")
  }
  checkSizes()
  expectError("not declared")(storageFor("main() { var x; x = (byte)(missing); return x; }"))
  expectError("not declared")(storageFor("main() { var x; x = (bad)(input); return x; }"))
  expectError("Run -varsize separately") {
    homework.Main.main(Array("-varsize", "-livevars", "examples/varsize.tip"))
  }
  println("L5: OK")
}
