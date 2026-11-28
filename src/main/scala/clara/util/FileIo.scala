package clara.util
// TODO move to clara.fs?

import java.nio.file.{Files, Path, Paths}
import java.nio.charset.StandardCharsets

object FileIo {

  def readFile(path: String): Either[String, String] = {
    try {
      Right(new String(Files.readAllBytes(Paths.get(path)), StandardCharsets.UTF_8))
    } catch {
      case e: Exception => Left(e.toString())
    }
  }

  def writeFile(path: Path, content: String): Either[String, Unit] = {
    try {
      Option(path.getParent).foreach(Files.createDirectories(_))
      Files.write(path, content.getBytes(StandardCharsets.UTF_8))

      Right(())
    } catch {
      case e: Exception => Left(e.toString())
    }
  }

}
