package clara

import java.nio.file.Paths

import clara.message.{Message, MessageFormat, MessageLevel}
import clara.util.FileIo

import clara.util.Safe._

object ClaraCli {

  case class Options(
    val inputPath: String,
    val outputDir: Option[String],
  )

  val OutputDir = "-o"

  def parseCmdLineOptions(args: List[String]) = {
    def unexpected(s: String) = Left(s"Unexpected command line argument: $s")
    def p(as: List[String], inputPath: Option[String], outputDir: Option[String]): Either[String, Options] = as match {
      case `OutputDir` :: str :: rest => p(rest, inputPath, Some(str))
      case str :: rest if inputPath.isEmpty => p(rest, Some(str), outputDir)
      case Nil => inputPath.toRight("Missing input file").map(Options(_, outputDir))
      case rest => unexpected(rest.safeString(" "))
    }

    p(args, None, None)
  }

  val usage = safe"""
  |Usage: [options] <input file>
  |Options:
  |  ${OutputDir}\toutput directory, the directory of the input file by default
  """.stripMargin

  def run(options: Options): Boolean = {
    val program = Compiler.compileProgram(options.inputPath)
    val outputDir = options.outputDir.map(Paths.get(_)).getOrElse(program.sourceRoot)
    val writeErrors = program.modules.getOrElse(Nil).flatMap { module =>
      val outputPath = outputDir.resolve(module.modulePath.outputFile)

      FileIo.writeFile(outputPath, module.js).fold(
        failure => Seq(Message.General(MessageLevel.Error, safe"Could not write file `${outputPath.toString}`: $failure")),
        _ => Nil,
      )
    }
    val messages = program.messages ++ writeErrors

    messages.map(MessageFormat.compact).foreach(println)

    messages.forall(_.level !== MessageLevel.Error)
  }

  def main(args: Array[String]): Unit = {
    val succeeded = parseCmdLineOptions(args.toList) match {
      case Right(options) => run(options)
      case Left(errorMessage) => {
        println(usage)
        println(errorMessage)
        false
      }
    }

    if (!succeeded) sys.exit(1)
  }

}
