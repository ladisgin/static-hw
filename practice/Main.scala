package homework

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Paths}
import tip.analysis.DeclarationAnalysis
import tip.ast.AstNodeData._
import tip.cfg._
import tip.parser.TipParser
import tip.util.Output

object Main {
  def main(args: Array[String]): Unit = {
    val analyses = Set("-types", "-sign", "-livevars", "-reaching", "-interval", "-varsize")
    if (!args.exists(analyses)) return tip.Tip.main(args)
    require(args.length >= 2 && !args.last.startsWith("-"), "Expected a TIP file as the last argument")
    val flags = args.init
    require(flags.forall(analyses), "Expected analysis flags followed by a TIP file")

    val path = Paths.get(args.last)
    val file = if (path.startsWith("examples") && !Files.exists(path)) Paths.get("tip").resolve(path) else path
    val source = new String(Files.readAllBytes(file), UTF_8)
    val program = new TipParser(source).InputLine.run().get
    implicit val declarations: DeclarationData =
      if (flags.contains("-varsize")) VariableSizeAnalysis.declarations(program, flags.length == 1)
      else new DeclarationAnalysis(program).analyze()
    lazy val cfg = IntraproceduralProgramCfg.generateFromProgram(program)
    val out = Files.createDirectories(Paths.get("build", "out"))

    def write(suffix: String, text: String): Unit = {
      val path = out.resolve(s"${file.getFileName}__$suffix")
      Files.write(path, text.getBytes(UTF_8))
      println(s"Results written to $path")
    }

    flags.foreach { flag =>
      def graph(states: Map[CfgNode, _], after: Boolean = true): Unit =
        write(flag.drop(1) + ".dot", cfg.toDot(Output.labeler(states, after), Output.dotIder))

      flag match {
        case "-types" =>
          implicit val types: TypeData = new TypeAnalysis(program).analyze()
          write("types.ttip", program.toTypedString)
        case "-sign" => graph(new Signs(cfg).analyze())
        case "-livevars" => graph(new LiveVarsAnalysis(cfg).analyze(), after = false)
        case "-reaching" => graph(new ReachingDefinitionsAnalysis(cfg).analyze())
        case "-interval" => graph(new Intervals(cfg).analyze())
        case "-varsize" =>
          val analysis = new VariableSizeAnalysis(cfg)
          val result = analysis.analyze()
          graph(result)
          analysis.storage(result).toList.sortBy { case (id, _) => (id.loc.line, id.loc.col) }
            .foreach { case (id, size) => println(s"$id => $size") }
      }
    }
  }
}
