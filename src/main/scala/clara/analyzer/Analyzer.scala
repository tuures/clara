package clara.analyzer

import clara.asg.Terms
import clara.ast.Ast
import clara.message.{Message, MessageLevel}

import impl._

// Ast => (Asg, Messages)
// Asg = Analyzed Semantic Graph

case class AnalyzedModule(result: AnResult[Terms.Block]) {
  def module: Option[Terms.Block] = result.value.toOption
  def messages: Seq[Message.Source] = {
    val warnings = result.log.warnings.map(Message.Source(MessageLevel.Warning, _))
    val errors = result.value.left.getOrElse(Seq()).map(Message.Source(MessageLevel.Error, _))

    (warnings ++ errors).sortBy(_.message.pos)
  }
}

object Analyzer {
  def analyzeModule(moduleBlock: Ast.Block): AnalyzedModule =
    AnalyzedModule(BlockAnalyzer.moduleBlockTerm(Env.empty, moduleBlock).run)
}
