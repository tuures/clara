package clara.analyzer

import clara.analyzer.impl.{An, AnLog}
import clara.asg.{Terms, Types}
import clara.ast.{NoPos, SourceInfo, SourcePos}
import clara.message.{Message, MessageLevel, PosMessage}
import clara.testutil.BaseSpec

class AnalyzerSpec extends BaseSpec {

  def anLogWarn(ms: PosMessage*): AnLog = AnLog(warnings = ms.toVector)

  test("AnalyzedModule.messages includes both warnings (log) and errors, with their levels") {
    val warning = PosMessage(NoPos, "a warning")
    val error = PosMessage(NoPos, "an error")

    val analysis = An.Invalid(Vector(error), anLogWarn(warning))
    val result = AnalyzedModule(analysis.run)

    assert(result.module === None)
    assert(result.messages === Seq(
      Message.Source(MessageLevel.Warning, warning),
      Message.Source(MessageLevel.Error, error),
    ))
  }

  test("AnalyzedModule.messages are in source order within each source, warnings and errors together") {
    val sourceA = SourceInfo.fromString("a.clara", "0123456789")
    val sourceB = SourceInfo.fromString("b.clara", "0123456789")
    def message(source: SourceInfo, index: Int) = PosMessage(SourcePos(source, index, None), "message")

    val warnings = Seq(message(sourceB, 1), message(sourceA, 5))
    val errors = Seq(message(sourceA, 7), message(sourceA, 3))

    val analysis = An.Invalid(errors.toVector, anLogWarn(warnings: _*))
    val result = AnalyzedModule(analysis.run)

    assert(result.messages === Seq(
      Message.Source(MessageLevel.Error, message(sourceA, 3)),
      Message.Source(MessageLevel.Warning, message(sourceA, 5)),
      Message.Source(MessageLevel.Error, message(sourceA, 7)),
      Message.Source(MessageLevel.Warning, message(sourceB, 1)),
    ))
  }

  test("AnalyzedModule.messages includes warnings on success") {
    val warning = PosMessage(NoPos, "a warning")

    val term = Terms.Block(Seq.empty, Types.Uni)

    val analysis = An.Valid(term, anLogWarn(warning))
    val result = AnalyzedModule(analysis.run)

    assert(result.module === Some(term))
    assert(result.messages === Seq(Message.Source(MessageLevel.Warning, warning)))
  }
}
