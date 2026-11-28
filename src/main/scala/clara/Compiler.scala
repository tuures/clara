package clara

import java.nio.file.{Path, Paths}

import clara.analyzer.Analyzer
import clara.jsemitter.JsEmitter
import clara.jsemitter.impl.JsPrinter
import clara.parser.Parser
import clara.message.{Message, MessageLevel}
import clara.util.FileIo

import clara.util.Safe._

case class ModulePath(segments: Seq[String]) {
  def outputFile: String = safe"${segments.safeString("/")}${Compiler.OutputExtension}"
}

case class CompiledModule(modulePath: ModulePath, js: String)

case class CompiledProgram(sourceRoot: Path, modules: Option[Seq[CompiledModule]], messages: Seq[Message])

object Compiler {
  val SourceExtension = ".clara"
  val OutputExtension = ".mjs"

  def compileProgram(entryPath: String): CompiledProgram = {
    val entry = Paths.get(entryPath)
    val sourceRoot = Option(entry.getParent).getOrElse(Paths.get(""))
    val modulePath = ModulePath(Seq(entry.getFileName.toString.stripSuffix(SourceExtension)))

    FileIo.readFile(entryPath) match {
      case Left(failure) =>
        val error = Message.General(MessageLevel.Error, safe"Could not read file `$entryPath`: $failure")

        CompiledProgram(sourceRoot, None, Seq(error))
      case Right(input) => Parser.parseString(entryPath, input) match {
        case Left(errors) => CompiledProgram(sourceRoot, None, errors.map(Message.Source(MessageLevel.Error, _)))
        case Right(moduleBlock) =>
          val analyzed = Analyzer.analyzeModule(moduleBlock)
          val modules = analyzed.module.map { module =>
            Seq(CompiledModule(modulePath, JsPrinter.printModule(JsEmitter.emitModule(module)) + "\n"))
          }

          CompiledProgram(sourceRoot, modules, analyzed.messages)
      }
    }
  }
}
