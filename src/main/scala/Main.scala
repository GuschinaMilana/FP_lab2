package function_programming_0

import function_programming_0.commandLineInterface.Menu
import function_programming_0.config.Loader
import function_programming_0.io.IO
import function_programming_0.report.Logger

import java.nio.file.{Files, Path, Paths}
import scala.util.Try

object Main {

  private def resolveConfigPath(args: Array[String]): Path =
    Paths.get(args.headOption.getOrElse("config.yaml"))

  private def ensureDefaultConfig(configPath: Path): IO[Unit] =
    IO.delay(Files.exists(configPath)).flatMap { exists =>
      if (exists) IO.unit
      else {
        for {
          _   <- IO.println(s"Конфигурация не найдена, будет использована конфигурация по умолчанию: $configPath")
          res <- Loader.save(configPath, Loader.createDefaultConfig)
          _   <- res match {
            case Right(_)  => Logger.info("Создана конфигурация по умолчанию.")
            case Left(err) => Logger.error(err)
          }
        } yield ()
      }
    }

  def program(args: Array[String]): IO[Unit] = {
    val configPath = resolveConfigPath(args)
    for {
      _ <- ensureDefaultConfig(configPath)
      _ <- new Menu(configPath).run()
    } yield ()
  }

  def main(args: Array[String]): Unit =
    Try(program(args).unsafeRun()).recover {
      case e: Throwable =>
        Logger.error(s"Внутренняя ошибка: ${e.getClass.getName}: ${e.getMessage}.").unsafeRun()
        System.err.println(s"Внутренняя ошибка: ${e.getMessage}.")
        sys.exit(1)
    }
}
