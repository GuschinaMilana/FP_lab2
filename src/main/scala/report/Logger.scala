package function_programming_0.report

import function_programming_0.io.IO
import java.io.{FileWriter, PrintWriter}
import java.nio.file.{Files, Path, Paths}
import java.time.LocalDateTime
import java.time.format.DateTimeFormatter

// Логгер - журнал работы программы
object Logger {
  private val fmt = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss")
  @volatile private var writer: Option[PrintWriter] = None
  @volatile private var logPath: Path = Paths.get("anonymizer.log")

  private def formatLine(time: LocalDateTime, level: LogLevel, msg: String): String = {
    val levelName = level match {
      case LogLevel.Info    => "INFO"
      case LogLevel.Warning => "WARN"
      case LogLevel.Error   => "ERROR"
    }
    s"[${time.format(fmt)}] [$levelName] $msg"
  }

  private def log(level: LogLevel, msg: String): IO[Unit] =
    IO.delay {
      synchronized {
        val now  = LocalDateTime.now()
        val line = formatLine(now, level, msg)

        writer match {
          case Some(w) => w.println(line)
          case None    => println(line)
        }
      }
    }

  def init(path: Path): IO[Unit] =
    IO.delay {
      synchronized {
        logPath = path
        Option(path.getParent).foreach(p => if (!Files.exists(p)) Files.createDirectories(p))
        val fw = new FileWriter(path.toFile, true)
        writer = Some(new PrintWriter(fw, true))
      }
    }.flatMap(_ => info("=== Запуск приложения ==="))

  def close(): IO[Unit] =
    info("=== Завершение приложения ===").flatMap { _ =>
      IO.delay {
        synchronized {
          writer.foreach(_.close())
          writer = None
        }
      }
    }

  def info(msg: String): IO[Unit] =
    log(LogLevel.Info, msg)

  def warn(msg: String): IO[Unit] =
    log(LogLevel.Warning, msg)

  def error(msg: String): IO[Unit] =
    log(LogLevel.Error, msg)

  sealed trait LogLevel
  object LogLevel {
    case object Info extends LogLevel
    case object Warning extends LogLevel
    case object Error extends LogLevel
  }
}
