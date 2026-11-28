package clara

import clara.testutil.BaseSpec
import clara.message.{Message, MessageFormat}
import clara.util.FileIo

import java.nio.file.{Files, Paths, Path}
import java.nio.charset.StandardCharsets
import java.util.Comparator
import scala.sys.process._

class E2eSpec extends BaseSpec {
  val fixturesDir = Paths.get("src/test/resources/e2e")

  def runModules(modules: Seq[CompiledModule], entry: ModulePath): (Int, String, String) = {
    val outputDir = Files.createTempDirectory("clara-e2e")

    try {
      modules.foreach { module =>
        FileIo.writeFile(outputDir.resolve(module.modulePath.outputFile), module.js).
          fold(failure => fail(s"Could not write the module `${module.modulePath.outputFile}`: $failure"), identity)
      }

      val stdout = new StringBuilder
      val stderr = new StringBuilder

      val exitCode = Seq("node", outputDir.resolve(entry.outputFile).toString) ! ProcessLogger(
        line => { stdout.append(line).append("\n"); () },
        line => { stderr.append(line).append("\n"); () },
      )

      (exitCode, stdout.toString.stripSuffix("\n"), stderr.toString.stripSuffix("\n"))
    } finally {
      Files.walk(outputDir).sorted(Comparator.reverseOrder[Path]()).forEach(Files.delete(_))
    }
  }

  def readFile(path: Path): Option[String] =
    if (Files.exists(path)) Some(new String(Files.readAllBytes(path), StandardCharsets.UTF_8).stripSuffix("\n"))
    else None

  def formatMessages(messages: Seq[Message]): String =
    messages.map(MessageFormat.compact).mkString("\n")

  // Discover and register all .clara files in the fixtures directory
  if (Files.exists(fixturesDir)) {
    Files.list(fixturesDir).toArray.map(_.asInstanceOf[Path]).filter(_.toString.endsWith(".clara")).sorted.foreach { claraPath =>
      val fileName = claraPath.getFileName.toString
      val testName = fileName.replaceFirst("\\.clara$", "")
      val outputPath = fixturesDir.resolve(testName + ".output")
      val messagesPath = fixturesDir.resolve(testName + ".messages")
      val expectedOutput = readFile(outputPath)
      val expectedMessages = readFile(messagesPath)

      if (expectedOutput.isDefined || expectedMessages.isDefined) {
        test(s"e2e: $testName") {
          val program = Compiler.compileProgram(claraPath.toString)

          expectedMessages.foreach { expected =>
            assert(formatMessages(program.messages) === expected, "Compiler message mismatch")
          }
          expectedOutput.foreach { expected =>
            val modules = program.modules.getOrElse(fail(s"Compilation failed:\n${formatMessages(program.messages)}"))
            val js = modules.map(_.js).mkString("\n")
            val (exitCode, stdout, stderr) = runModules(modules, ModulePath(Seq(testName)))

            assert(exitCode === 0, s"Node.js exited with code $exitCode\nstderr: $stderr\njs:\n$js")
            assert(stdout === expected, s"Output mismatch.\nExpected:\n$expected\nActual:\n$stdout\njs:\n$js")
          }
        }
      }
    }
  }

}
