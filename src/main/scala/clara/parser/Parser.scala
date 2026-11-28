package clara.parser

import clara.ast.{Ast, SourceInfo, SourcePos}
import clara.message.PosMessage
import clara.util.Safe._

import fastparse.{parse, Parsed}

object Parser {
  def parseString(sourceName: String, input: String): Either[Seq[PosMessage], Ast.Block] = {
    val sourceInfo = SourceInfo.fromString(sourceName, input)

    parse(input, ParserImpls(Some(sourceInfo)).moduleBlock(_)) match {
      case Parsed.Success(block, index) => {
        assert(index === sourceInfo.length, "Parser did not fully consume the input")

        Right(block)
      }
      case f: Parsed.Failure =>
        val pos = SourcePos(sourceInfo, f.index, None)
        val message = "Syntax error: expected " + f.trace(true).terminals
        Left(Seq(PosMessage(pos, message)))
    }
  }
}
