package function_programming_0.io

import function_programming_0.matching.{Conflict, ConflictKiller, Match, Matcher}
import function_programming_0.model.Rule
import function_programming_0.replace.{RegistryOfPseudonyms, Replacer}
import function_programming_0.report.Logger

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.collection.mutable
import scala.util.Try

case class FilePreview(
                        path: Path,
                        matches: List[Match],
                        conflicts: List[Conflict],
                        previewText: String
                      )

sealed trait ProcessingResult
object ProcessingResult {
  case class Success(
                      outputPath: Path,
                      matchesByRule: Map[String, Int],
                      conflicts: Int
                    ) extends ProcessingResult

  case class Failure(
                      message: String
                    ) extends ProcessingResult
}

case class FileResult(
                       path: Path,
                       result: ProcessingResult
                     )

object FileProcessor {

  // ==========================================
  // 1. ЧИСТАЯ ЛОГИКА (без IO и побочных эффектов)
  // ==========================================

  private def analyzeText(path: Path, text: String, rules: List[Rule]): FilePreview = {
    val all = Matcher.findAll(text, rules)
    val res = ConflictKiller.resolve(all)
    FilePreview(path, res.accepted, res.conflicts, text)
  }

  private def transformText(preview: FilePreview): (String, Map[String, Int], String) = {
    val text = preview.previewText
    val registry = new RegistryOfPseudonyms
    val listIndices = mutable.Map.empty[String, Int]
    val sorted = preview.matches.sortBy(_.start)
    val sb = new StringBuilder
    var pos = 0
    val perRule = mutable.Map.empty[String, Int].withDefaultValue(0)

    sorted.foreach { m =>
      if (m.start >= pos) {
        sb.append(text.substring(pos, m.start))
        sb.append(Replacer(m, registry, listIndices))
        perRule(m.rule.id) += 1
        pos = m.end
      }
    }
    if (pos < text.length) sb.append(text.substring(pos))

    val json = registry.snapshot
      .map { case (k, v) => s"${escapeJson(k)}:${escapeJson(v)}" }
      .mkString("{", ",", "}")

    (sb.toString, perRule.toMap, json)
  }

  private def resolveOutPath(previewPath: Path, outputDir: Path, baseDir: Option[Path], preserveStructure: Boolean): Path =
    baseDir match {
      case Some(base) if preserveStructure =>
        val rel = base.toAbsolutePath.normalize().relativize(previewPath.toAbsolutePath.normalize())
        outputDir.resolve(rel)
      case _ =>
        outputDir.resolve(previewPath.getFileName.toString)
    }

  private def escapeJson(s: String): String =
    "\"" + s.replace("\\", "\\\\").replace("\"", "\\\"").replace("\n", "\\n") + "\""


  private def readTextFile(path: Path): IO[Either[Throwable, String]] =
    IO.delay(Try(new String(Files.readAllBytes(path), StandardCharsets.UTF_8)).toEither)

  private def writeOutputFiles(outPath: Path, content: String, keepAliases: Boolean, aliasJson: String): IO[Either[Throwable, Unit]] =
    IO.delay {
      Try {
        Files.createDirectories(outPath.getParent)
        Files.write(outPath, content.getBytes(StandardCharsets.UTF_8))
        if (keepAliases) {
          val aliasFile = outPath.resolveSibling(outPath.getFileName.toString + ".aliases.json")
          Files.write(aliasFile, aliasJson.getBytes(StandardCharsets.UTF_8))
        }
        ()
      }.toEither
    }

  // ==========================================
  // 3. ПУБЛИЧНЫЙ API С КОМПОЗИЦИЕЙ В IO
  // ==========================================

  def analyze(path: Path, rules: List[Rule]): IO[Either[String, FilePreview]] =
    readTextFile(path).flatMap {
      case Right(text) =>
        // Чистый анализ оборачиваем обратно в IO.pure
        IO.pure(Right(analyzeText(path, text, rules)))
      case Left(e) =>
        val msg = s"Ошибка чтения ${path.getFileName}: ${e.getMessage}"
        Logger.error(msg).map(_ => Left(msg))
    }

  def process(
               preview: FilePreview,
               outputDir: Path,
               baseDir: Option[Path],
               preserveStructure: Boolean,
               keepAliases: Boolean
             ): IO[FileResult] = {

    val (transformedText, perRule, aliasJson) = transformText(preview)
    val outPath = resolveOutPath(preview.path, outputDir, baseDir, preserveStructure)

    writeOutputFiles(outPath, transformedText, keepAliases, aliasJson).flatMap {
      case Right(_) =>
        Logger.info(s"Файл обработан: ${preview.path.getFileName} -> ${outPath.getFileName}").map { _ =>
          FileResult(
            preview.path,
            ProcessingResult.Success(outPath, perRule, preview.conflicts.size)
          )
        }
      case Left(e) =>
        Logger.error(s"Ошибка записи ${preview.path.getFileName}: ${e.getMessage}").map { _ =>
          FileResult(
            preview.path,
            ProcessingResult.Failure(s"Ошибка записи: ${e.getMessage}")
          )
        }
    }
  }
}
