package function_programming_0.io

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters._

sealed trait Selection
object Selection {
  case class SingleFile(path: Path) extends Selection
  case class MultipleFiles(paths: List[Path]) extends Selection
  case class Directory(path: Path, recursive: Boolean) extends Selection
}

object FileScanner {

  private def isAllowed(p: Path, allowed: Set[String]): Boolean = {
    val name = p.getFileName.toString.toLowerCase
    allowed.exists(ext => name.endsWith(ext))
  }

  private def notInOutput(p: Path, absOut: Path): Boolean = {
    val abs = p.toAbsolutePath.normalize()
    !abs.startsWith(absOut)
  }

  //обращение к диску — возвращаем IO[List[Path]]
  def scan(sel: Selection, allowedExtensions: List[String], outputDir: Path): IO[List[Path]] =
    IO.delay {
      val allowed = allowedExtensions.map(_.toLowerCase).toSet
      val absOut  = outputDir.toAbsolutePath.normalize()

      sel match {
        case Selection.SingleFile(p) =>
          if (Files.exists(p) && isAllowed(p, allowed) && notInOutput(p, absOut)) List(p)
          else Nil

        case Selection.MultipleFiles(ps) =>
          ps.filter(p => Files.exists(p) && isAllowed(p, allowed) && notInOutput(p, absOut))

        case Selection.Directory(dir, recursive) =>
          if (!Files.isDirectory(dir)) Nil
          else {
            val stream = Files.walk(dir, if (recursive) Int.MaxValue else 1)
            try {
              stream.iterator().asScala
                .filter(p => Files.isRegularFile(p))
                .filter(p => isAllowed(p, allowed))
                .filter(p => notInOutput(p, absOut))
                .toList
                .sortBy(_.toString)
            } finally stream.close()
          }
      }
    }
}
