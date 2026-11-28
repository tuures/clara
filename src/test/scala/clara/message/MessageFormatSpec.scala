package clara.message

import clara.ast.{SourceInfo, SourcePos}
import clara.testutil.BaseSpec

class MessageFormatSpec extends BaseSpec {

  val source = SourceInfo.fromString("a.clara", "x = nope\n")

  test("compact: a source message has the level, the position and the message on one line") {
    val message = PosMessage(SourcePos(source, 4, Some(8)), "Unknown value `nope`")

    assert(MessageFormat.compact(Message.Source(MessageLevel.Error, message)) === "error: a.clara:1:5(–8): Unknown value `nope`")
    assert(MessageFormat.compact(Message.Source(MessageLevel.Warning, message)) === "warning: a.clara:1:5(–8): Unknown value `nope`")
  }

  test("compact: a general message has the level and the message") {
    val message = Message.General(MessageLevel.Error, "Could not read file `a.clara`")

    assert(MessageFormat.compact(message) === "error: Could not read file `a.clara`")
  }
}
