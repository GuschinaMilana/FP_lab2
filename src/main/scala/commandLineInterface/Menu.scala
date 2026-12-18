package function_programming_0.commandLineInterface

import function_programming_0.config.Loader
import function_programming_0.io.{FilePreview, FileProcessor, FileScanner, IO, ProcessingResult, Selection}
import function_programming_0.model._
import function_programming_0.report.{Logger, Report}
import model.{PolicyChecker, PolicyResolver, ResolvedPolicy}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import java.time.LocalDateTime
import scala.util.Try

object IOListOps {
  def traverse[A, B](list: List[A])(f: A => IO[B]): IO[List[B]] =
    list.foldRight(IO.pure(List.empty[B]))((a, acc) => f(a).flatMap(b => acc.map(b :: _)))
}

class Menu(initialConfigPath: Path) {

  def run(): IO[Unit] =
    for {
      loaded  <- Loader.load(initialConfigPath)
      initCfg  = loaded.getOrElse(Loader.createDefaultConfig)
      _       <- Logger.init(Paths.get(initCfg.settings.logFile))
      _       <- Logger.info(s"Загружена конфигурация: $initialConfigPath.")
      _       <- loop(initCfg)
      _       <- Logger.close()
    } yield ()

  private def loop(conf: AppConfig): IO[Unit] = {
    val menuText = ("\nДля выбора действия введите цифру из меню:" ::
      numberedCommands.zipWithIndex.map { case (c, i) => s"${i + 1} - ${c.title}" } :::
      List(s"0 - ${MenuCommand.Exit.title}")).mkString("\n")

    for {
      _    <- IO.println(menuText)
      pick <- prompt("> ")
      _    <- commandByInput.get(pick) match {
        case Some(MenuCommand.Exit) => IO.unit
        case Some(cmd)              => executeCommand(cmd, conf).flatMap(loop)
        case None                   => IO.println(s"Неизвестная команда: $pick.")
          .flatMap(_ => Logger.warn("Неизвестная команда."))
          .flatMap(_ => loop(conf))
      }
    } yield ()
  }

  sealed trait MenuCommand { def title: String }
  object MenuCommand {
    case object ListPolicies   extends MenuCommand { val title = "Показать политики" }
    case object ShowPolicy     extends MenuCommand { val title = "Показать политику и правила" }
    case object CreatePolicy   extends MenuCommand { val title = "Создать новую политику" }
    case object EditPolicy     extends MenuCommand { val title = "Изменить существующую политику" }
    case object DeletePolicy   extends MenuCommand { val title = "Удалить политику" }
    case object ComposePolicy  extends MenuCommand { val title = "Составить политику из существующих" }
    case object ValidateConfig extends MenuCommand { val title = "Проверить конфигурацию системы" }
    case object ProcessFiles   extends MenuCommand { val title = "Обработать файлы" }
    case object PreviewMatches extends MenuCommand { val title = "Предварительный просмотр совпадений" }
    case object ReloadConfig   extends MenuCommand { val title = "Перезагрузить конфигурацию" }
    case object SaveConfig     extends MenuCommand { val title = "Сохранить конфигурацию" }
    case object Exit           extends MenuCommand { val title = "Выход из программы" }
  }

  private val numberedCommands: List[MenuCommand] = List(
    MenuCommand.ListPolicies, MenuCommand.ShowPolicy, MenuCommand.CreatePolicy,
    MenuCommand.EditPolicy, MenuCommand.DeletePolicy, MenuCommand.ComposePolicy,
    MenuCommand.ValidateConfig, MenuCommand.ProcessFiles, MenuCommand.PreviewMatches,
    MenuCommand.ReloadConfig, MenuCommand.SaveConfig
  )

  private val commandByInput: Map[String, MenuCommand] =
    numberedCommands.zipWithIndex.map { case (c, i) => ((i + 1).toString, c) }.toMap + ("0" -> MenuCommand.Exit)

  private def executeCommand(cmd: MenuCommand, conf: AppConfig): IO[AppConfig] = cmd match {
    case MenuCommand.ListPolicies   => listPolicies(conf).map(_ => conf)
    case MenuCommand.ShowPolicy     => showPolicy(conf).map(_ => conf)
    case MenuCommand.CreatePolicy   => createPolicy(conf)
    case MenuCommand.EditPolicy     => editPolicy(conf)
    case MenuCommand.DeletePolicy   => deletePolicy(conf)
    case MenuCommand.ComposePolicy  => composePolicy(conf)
    case MenuCommand.ValidateConfig => validateConfig(conf).map(_ => conf)
    case MenuCommand.ProcessFiles   => processFiles(conf).map(_ => conf)
    case MenuCommand.PreviewMatches => previewMatches(conf).map(_ => conf)
    case MenuCommand.ReloadConfig   => reload(conf)
    case MenuCommand.SaveConfig     => save(conf).map(_ => conf)
    case MenuCommand.Exit           => IO.pure(conf)
  }

  private def prompt(msg: String): IO[String] = IO.readLine(msg).map(_.trim)
  private def splitTrim(s: String, sep: String): List[String] = s.split(sep).map(_.trim).filter(_.nonEmpty).toList

  private def save(conf: AppConfig): IO[Unit] =
    Loader.save(initialConfigPath, conf).flatMap {
      case Right(_)  => Logger.info(s"Конфигурация сохранена: $initialConfigPath.")
      case Left(err) => Logger.error(err).flatMap(_ => IO.println(err))
    }

  private def reload(conf: AppConfig): IO[AppConfig] =
    Loader.load(initialConfigPath).flatMap {
      case Right(c)  => Logger.info("Конфигурация перезагружена.").map(_ => c)
      case Left(err) => Logger.error(err).flatMap(_ => IO.println(err)).map(_ => conf)
    }

  private def listPolicies(conf: AppConfig): IO[Unit] = {
    val lines = "Список всех политик:" :: conf.policies.toList.sortBy(_._1).map { case (name, p) =>
      s" - $name: ${p.description} (правила=${p.rules.size}, включения=${p.includes.mkString(",")})"
    }
    IO.println(lines.mkString("\n"))
  }

  private def showPolicy(conf: AppConfig): IO[Unit] =
    prompt("Введите имя политики: ").flatMap { name =>
      conf.policies.get(name) match {
        case None => IO.println(s"Политика '$name' не найдена.")
        case Some(p) =>
          val inc = if (p.includes.nonEmpty) List(s"Включает: ${p.includes.mkString(", ")}") else Nil
          val rules = p.rules.map(r =>
            s" [${if (r.active) "x" else " "}] id=${r.id} name=${r.name} prio=${r.priority}\n   desc: ${r.description}\n   search: ${r.search} | replace: ${r.replacement}"
          )
          IO.println((List(s"Политика '$name': ${p.description}") ++ inc ++ List("Правила:") ++ rules).mkString("\n"))
      }
    }

  private def createPolicy(conf: AppConfig): IO[AppConfig] =
    for {
      name <- prompt("Введите имя новой политики: ")
      res  <- if (name.isEmpty || conf.policies.contains(name)) IO.println("Некорректное или занятое имя.").map(_ => conf)
      else for {
        desc   <- prompt("Введите описание политики: ")
        updated = conf.copy(policies = conf.policies + (name -> Policy(name, desc)))
        _      <- Logger.info(s"Создана политика: $name.")
        _      <- save(updated)
      } yield updated
    } yield res

  private def deletePolicy(conf: AppConfig): IO[AppConfig] =
    prompt("Введите имя политики для удаления: ").flatMap { name =>
      if (!conf.policies.contains(name)) IO.println(s"Политика '$name' не найдена.").map(_ => conf)
      else {
        val updated = conf.copy(policies = conf.policies - name)
        Logger.info(s"Удалена политика: $name.").flatMap(_ => save(updated)).map(_ => updated)
      }
    }

  private def composePolicy(conf: AppConfig): IO[AppConfig] =
    for {
      name <- prompt("Введите имя новой составной политики: ")
      res  <- if (name.isEmpty || conf.policies.contains(name)) IO.println("Некорректное или занятое имя.").map(_ => conf)
      else for {
        _       <- IO.println("Доступные политики: " + conf.policies.keys.mkString(", "))
        incList <- prompt("Имена включаемых политик через запятую: ").map(splitTrim(_, ","))
        missing  = incList.filterNot(conf.policies.contains)
        next    <- if (missing.nonEmpty) IO.println(s"Не найдены: ${missing.mkString(", ")}").map(_ => conf)
        else for {
          desc   <- prompt("Описание политики: ")
          updated = conf.copy(policies = conf.policies + (name -> Policy(name, desc, Nil, incList)))
          _      <- Logger.info(s"Создана составная политика: $name.")
          _      <- save(updated)
        } yield updated
      } yield next
    } yield res

  private def editPolicy(conf: AppConfig): IO[AppConfig] =
    prompt("Имя политики для изменения: ").flatMap { name =>
      conf.policies.get(name) match {
        case None => IO.println(s"Политика '$name' не найдена.").map(_ => conf)
        case Some(pol) =>
          val opts = "1 - Описание | 2 - +Правило | 3 - -Правило | 4 - Вкл/Выкл правило | 5 - +Include | 6 - -Include"
          for {
            _       <- IO.println(opts)
            choice  <- prompt("> ")
            updated <- applyPolicyEdit(choice, name, pol, conf)
            _       <- if (updated != conf) save(updated) else IO.unit
          } yield updated
      }
    }

  private def applyPolicyEdit(choice: String, name: String, pol: Policy, conf: AppConfig): IO[AppConfig] = {
    def update(p: Policy, logMsg: String): IO[AppConfig] =
      Logger.info(logMsg).map(_ => conf.copy(policies = conf.policies + (name -> p)))

    choice match {
      case "1" => prompt("Новое описание: ").flatMap(d => update(pol.copy(description = d), s"Изменено описание $name"))
      case "2" => readRule().flatMap {
        case Some(r) if !pol.rules.exists(_.id == r.id) => update(pol.copy(rules = pol.rules :+ r), s"Добавлено правило ${r.id}")
        case Some(r) => IO.println(s"Правило ${r.id} уже существует.").map(_ => conf)
        case None    => IO.println("Правило не создано.").map(_ => conf)
      }
      case "3" => prompt("ID правила: ").flatMap(id => update(pol.copy(rules = pol.rules.filterNot(_.id == id)), s"Удалено правило $id"))
      case "4" => prompt("ID правила: ").flatMap { id =>
        val rules = pol.rules.map(r => if (r.id == id) r.copy(active = !r.active) else r)
        update(pol.copy(rules = rules), s"Переключено правило $id")
      }
      case "5" => prompt("Имя включаемой политики: ").flatMap { inc =>
        if (conf.policies.contains(inc) && !pol.includes.contains(inc))
          update(pol.copy(includes = pol.includes :+ inc), s"Включена $inc в $name")
        else IO.println("Политика не найдена или уже включена.").map(_ => conf)
      }
      case "6" => prompt("Имя исключаемой политики: ").flatMap { inc =>
        update(pol.copy(includes = pol.includes.filterNot(_ == inc)), s"Исключена $inc из $name")
      }
      case _ => IO.println("Неизвестный режим.").map(_ => conf)
    }
  }

  private def readRule(): IO[Option[Rule]] =
    for {
      id  <- prompt("ID правила: ")
      res <- if (id.isEmpty) IO.pure(None)
      else for {
        name <- prompt("Имя правила: ")
        desc <- prompt("Описание: ")
        _    <- IO.println("Поиск: 1 - Точный | 2 - Regex | 3 - Словарь (через |) | 4 - Встроенный (email, phone, ipv4, url, password, token)")
        sOpt <- prompt("> ").flatMap {
          case "1" => prompt("Значение: ").map(v => Some(SearchMethod.Exact(v)))
          case "2" => prompt("Regex: ").flatMap(p => prompt("Флаг: ").map(f => Some(SearchMethod.Regex(p, f))))
          case "3" => prompt("Значения через | : ").map(s => Some(SearchMethod.Dictionary(splitTrim(s, "\\|"))))
          case "4" => prompt("Тип: ").map(k => Some(SearchMethod.Builtin(k)))
          case _   => IO.pure(None)
        }
        rOpt <- sOpt match {
          case None => IO.pure(None)
          case Some(sm) =>
            for {
              _    <- IO.println("Замена: 1 - Константа | 2 - Удаление | 3 - Маска | 4 - Псевдоним | 5 - Из списка (через |)")
              rep  <- prompt("> ").flatMap {
                case "1" => prompt("Значение: ").map(v => Some(Replacement.Constant(v)))
                case "2" => IO.pure(Some(Replacement.Delete))
                case "3" => prompt("Символов в начале: ").flatMap(p => prompt("В конце: ").map(s =>
                  Some(Replacement.Mask(Try(p.toInt).getOrElse(0), Try(s.toInt).getOrElse(0)))))
                case "4" => prompt("Префикс: ").map(v => Some(Replacement.Alias(v)))
                case "5" => prompt("Значения через | : ").map(s => Some(Replacement.FromList(splitTrim(s, "\\|"))))
                case _   => IO.pure(None)
              }
              rule <- rep match {
                case None => IO.pure(None)
                case Some(rm) =>
                  for {
                    prio <- prompt("Приоритет (0): ").map(s => Try(s.toInt).getOrElse(0))
                    act  <- prompt("Активно? (y/n): ").map(_.toLowerCase.startsWith("y"))
                  } yield Some(Rule(id, name, desc, sm, rm, prio, act))
              }
            } yield rule
        }
      } yield rOpt
    } yield res

  private def validateConfig(conf: AppConfig): IO[Unit] = {
    val issues = PolicyChecker.validate(conf)
    val msg = if (issues.isEmpty) "Конфигурация корректна." else ("Проблемы:" :: issues.map(" - " + _)).mkString("\n")
    IO.println(msg).flatMap(_ => Logger.info(s"Проверка конфигурации: ошибок=${issues.size}."))
  }

  private def prepareExecution(conf: AppConfig): IO[Option[(String, ResolvedPolicy, Selection, Option[Path])]] =
    for {
      _       <- IO.println("Доступные политики: " + conf.policies.keys.mkString(", "))
      polName <- prompt("Введите имя политики: ")
      res     <- PolicyResolver.resolve(polName, conf.policies) match {
        case Left(err) => IO.println("Ошибка: " + err).map(_ => None)
        case Right(resolved) =>
          for {
            _   <- IOListOps.traverse(resolved.overrides)(o => IO.println("Переопределение: " + o))
            _   <- IO.println("Источник: 1 - Один файл | 2 - Несколько (через ;) | 3 - Каталог | 4 - Каталог рекурсивно")
            sel <- prompt("> ").flatMap {
              case "1" => prompt("Путь: ").map(p => Some(Selection.SingleFile(Paths.get(p)) -> None))
              case "2" => prompt("Пути через ; : ").map(s => Some(Selection.MultipleFiles(splitTrim(s, ";").map(Paths.get(_))) -> None))
              case "3" => prompt("Каталог: ").map(d => Some(Selection.Directory(Paths.get(d), recursive = false) -> Some(Paths.get(d))))
              case "4" => prompt("Каталог: ").map(d => Some(Selection.Directory(Paths.get(d), recursive = true) -> Some(Paths.get(d))))
              case _   => IO.pure(None)
            }
          } yield sel.map { case (s, base) => (polName, resolved, s, base) }
      }
    } yield res

  private def previewMatches(conf: AppConfig): IO[Unit] =
    prepareExecution(conf).flatMap {
      case None => IO.unit
      case Some((_, resPol, srcSel, _)) =>
        for {
          files <- FileScanner.scan(srcSel, conf.settings.allowedExtensions, Paths.get(conf.settings.outputDir))
          _     <- IO.println(s"Найдено файлов: ${files.size}. Анализ...")
          _     <- IOListOps.traverse(files) { f =>
            FileProcessor.analyze(f, resPol.rules).flatMap {
              case Left(e) => IO.println(s"- Файл ${f.getFileName}: $e.")
              case Right(prev) =>
                val items = prev.matches.take(20).map(m => s"    [${m.rule.id}] ${m.start}-${m.end} (len=${m.end - m.start})")
                val more  = if (prev.matches.size > 20) List(s"    ... и ещё ${prev.matches.size - 20}") else Nil
                IO.println((List(s"\n- ${f.getFileName}: совпадений=${prev.matches.size}, конфликтов=${prev.conflicts.size}") ++ items ++ more).mkString("\n"))
            }
          }
        } yield ()
    }

  private def processFiles(conf: AppConfig): IO[Unit] =
    prepareExecution(conf).flatMap {
      case None => IO.unit
      case Some((pol, resPol, srcSel, baseDir)) =>
        val outDir = Paths.get(conf.settings.outputDir).toAbsolutePath.normalize()
        FileScanner.scan(srcSel, conf.settings.allowedExtensions, outDir).flatMap {
          case Nil => IO.println("Нет подходящих файлов.")
          case files =>
            for {
              _     <- IO.println(s"Найдено файлов: ${files.size}. Анализ...")
              scans <- IOListOps.traverse(files)(f => FileProcessor.analyze(f, resPol.rules).map(f -> _))
              good   = scans.collect { case (f, Right(p)) => f -> p }
              failed = scans.collect { case (f, Left(e))  => f -> e }
              _     <- IO.println(s"Всего совпадений: ${good.map(_._2.matches.size).sum}, конфликтов: ${good.map(_._2.conflicts.size).sum}.")
              _     <- IOListOps.traverse(good.zipWithIndex) { case ((f, p), i) =>
                IO.println(f"  ${i + 1}%3d) ${f.getFileName} совпадения=${p.matches.size} конфликты=${p.conflicts.size}")
              }
              idx   <- prompt("Номер файла для деталей (или Enter): ")
              _     <- Try(idx.toInt).toOption.filter(i => i >= 1 && i <= good.size).fold(IO.unit) { i =>
                val (f, p) = good(i - 1)
                val details = p.matches.map(m => s"  [${m.rule.id}] ${m.start}-${m.end}") ++
                  p.conflicts.map(c => s"  конфликт ${c.start}-${c.end}: ${c.matches.map(_.rule.id).mkString(",")}")
                IO.println((s"Файл: $f" :: details).mkString("\n"))
              }
              ok    <- prompt("Применить политику и создать копии? (y/n): ").map(_.toLowerCase.startsWith("y"))
              _     <- if (!ok) IO.println("Операция отменена.")
              else runAnonymization(pol, resPol, good, failed.size, outDir, baseDir, conf)
            } yield ()
        }
    }

  private def runAnonymization(
                                pol: String, resPol: ResolvedPolicy, good: List[(Path, FilePreview)],
                                failedCount: Int, outDir: Path, baseDir: Option[Path], conf: AppConfig
                              ): IO[Unit] =
    for {
      _      <- IO.delay(Files.createDirectories(outDir))
      tStart <- IO.delay(LocalDateTime.now())
      _      <- Logger.info(s"Начало обработки '$pol', файлов=${good.size}.")
      res    <- IOListOps.traverse(good) { case (_, p) =>
        FileProcessor.process(p, outDir, baseDir, conf.settings.preserveStructure, conf.settings.keepAliasMapping)
      }
      tEnd   <- IO.delay(LocalDateTime.now())
      okCnt   = res.count(_.result.isInstanceOf[ProcessingResult.Success])
      _      <- Logger.info(s"Завершено: успешно=$okCnt.")
      rpt     = Report.build(resPol, tStart, tEnd, res, failedCount, outDir)
      _      <- IO.println(rpt.render)
      rptPath = outDir.resolve("report.txt")
      _      <- IO.delay(Files.write(rptPath, rpt.render.getBytes(StandardCharsets.UTF_8)))
      _      <- IO.println(s"Отчёт сохранён: $rptPath.")
    } yield ()
}
