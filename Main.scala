import java.nio.file.{Path, Paths}
import scala.util.control.NonFatal

// Точка входа: связывает разбор команды, бизнес-логику
// Здесь находится единственный запуск IO.

@main
def main(): Unit =
  application.run()

// Всё приложение описано одним IO[Unit].
// Ни один эффект не выполняется, пока не вызван run() в @main.
private def application: IO[Unit] =
  val ui = ConsoleUi
  val clock = SystemClock

  loadConfig(ui).flatMap { config =>
    ui.println("report-shell запущен. Введите 'help' для списка команд.").flatMap { _ =>
      currentDirectory().flatMap { directory =>
        runLoop(AppState(config, None, directory, skipNext = false), ui, clock)
      }
    }
  }

// Цикл меню. Рекурсия выражается через flatMap:
// следующий шаг создаётся только после выполнения предыдущего.
private def runLoop(initial: AppState, ui: Ui, clock: Clock): IO[Unit] =
  def loop(state: AppState): IO[Unit] =
    ui.print("report-shell> ").flatMap { _ =>
      ui.readLine("").flatMap {
        case None => IO.pure(())
        case Some(line) =>
          val trimmed = line.trim
          if trimmed.isEmpty then loop(state)
          else
            CommandParser.parse(trimmed) match
              case Left(error) =>
                ui.println(Messages.commandError(error)).flatMap(_ => loop(state))
              case Right(command) =>
                handle(command, state, ui, clock).flatMap { case (next, continue) =>
                  if continue then loop(next) else IO.pure(())
                }
      }
    }

  loop(initial)

private def handle(
                    command: Command,
                    state: AppState,
                    ui: Ui,
                    clock: Clock
                  ): IO[(AppState, Boolean)] =
  command match
    case StartSession(name) =>
      state.session match
        case None =>
          startNewSession(state, name, ui, clock).map(session => (session, true))
        case Some(active) =>
          ui.println(s"Уже есть активная сессия: ${active.name}").flatMap { _ =>
            ui.choose("Ваш выбор: ", SessionMenu.options).flatMap {
              case Some(ContinueCurrent) =>
                ui.println("Продолжаем текущую сессию.")
                  .map(_ => (state, true))
              case Some(FinishCurrentAndStartNew) =>
                endSession(state, ui, clock).flatMap { ended =>
                  startNewSession(ended, name, ui, clock).map(session => (session, true))
                }
              case Some(DiscardCurrentAndStartNew) =>
                ui.println("Незавершённая сессия отменена.").flatMap { _ =>
                  startNewSession(state.copy(session = None), name, ui, clock)
                    .map(session => (session, true))
                }
              case None =>
                ui.println("Неизвестный выбор. Оставлена текущая сессия.")
                  .map(_ => (state, true))
            }
          }

    case EndSession =>
      endSession(state, ui, clock).map(session => (session, true))

    case AddStep(title) =>
      SessionLogic.addStep(state.session, title) match
        case Left(NoActiveSession) =>
          ui.println("Сначала начните сессию: starts \"Название\"")
            .map(_ => (state, true))
        case Right(updated) =>
          val index = updated.steps.size - 1
          ui.println(s"Новый шаг: ${SessionLogic.stepDisplayName(updated.steps.last, index)}")
            .map(_ => (state.copy(session = Some(updated)), true))

    case AddNote(text) =>
      SessionLogic.addNote(state.session, text) match
        case Left(error) =>
          ui.println(Messages.sessionError(error)).map(_ => (state, true))
        case Right(updated) =>
          ui.println("Заметка добавлена.")
            .map(_ => (state.copy(session = Some(updated)), true))

    case SkipNextCommand =>
      ui.println("Следующая команда будет выполнена, но не попадёт в отчёт.")
        .map(_ => (state.copy(skipNext = true), true))

    case ShowStatus =>
      SessionLogic.status(state.session, state.currentDir) match
        case Left(error) =>
          ui.println(Messages.sessionError(error)).map(_ => (state, true))
        case Right(status) =>
          ui.println(View.status(status).mkString("\n")).map(_ => (state, true))

    case SetRootDirectory(path) =>
      state.session match
        case None =>
          ui.println("Нет активной сессии.").map(_ => (state, true))
        case Some(_) =>
          val requested = path.getOrElse(".")
          val resolved: IO[Either[ShellError, String]] =
            if requested == "." then IO.pure(Right(state.currentDir))
            else Shell.resolveDirectory(state.currentDir, requested)

          resolved.flatMap {
            case Left(error) =>
              ui.println(Messages.shellError(error)).map(_ => (state, true))
            case Right(target) =>
              SessionLogic.setRoot(state.session, target) match
                case Left(error) =>
                  ui.println(Messages.sessionError(error)).map(_ => (state, true))
                case Right(updated) =>
                  ui.println(s"Корневой каталог установлен: $target")
                    .map(_ => (state.copy(session = Some(updated)), true))
          }

    case PreviewReport =>
      state.session match
        case None =>
          ui.println("Нет активной сессии.").map(_ => (state, true))
        case Some(active) =>
          clock.now().flatMap { now =>
            SessionLogic.preview(Some(active), state.config.rules, now) match
              case Left(error) =>
                ui.println(Messages.sessionError(error)).map(_ => (state, true))
              case Right(report) =>
                val fileName = "draft-" + SessionLogic.slug(active.name) + ".md"
                persistReport(
                  state.config.reportDirectory,
                  fileName,
                  report,
                  path => s"Предварительный отчёт создан: ${path.toString}",
                  ui
                ).map(_ => (state, true))
          }

    case ChangeDirectory(target, text) =>
      val requested = target.getOrElse("~")
      Shell.resolveDirectory(state.currentDir, requested).flatMap {
        case Left(error) =>
          ui.println(Messages.shellError(error)).map(_ => (state, true))
        case Right(newDir) =>
          clock.now().flatMap { now =>
            val record = CommandRecord(
              text = text,
              directoryBefore = state.currentDir,
              directoryAfter = newDir,
              exitCode = 0,
              stdout = "",
              stderr = "",
              startTime = now,
              endTime = now,
              durationMillis = 0,
              includeInReport = true
            )
            val moved = state.copy(currentDir = newDir)
            val recorded = SessionLogic.record(state.session, record, state.skipNext) match
              case Right(updated) => moved.copy(session = Some(updated), skipNext = false)
              case Left(_) => moved
            warnIfOutsideRoot(recorded, ui).map(_ => (recorded, true))
          }
      }

    case RunShell(text) =>
      Shell.run(text, state.currentDir, state.config.shell, clock).flatMap {
        case Left(error) =>
          ui.println(Messages.shellError(error)).map(_ => (state, true))
        case Right(result) =>
          val printStdout =
            if result.stdout.nonEmpty then ui.println(result.stdout) else IO.pure(())
          val printStderr =
            if result.stderr.nonEmpty then ui.println(result.stderr) else IO.pure(())
          val printExit =
            if result.exitCode != 0 then
              ui.println(s"Команда завершилась с кодом ${result.exitCode}.")
            else IO.pure(())

          printStdout
            .flatMap(_ => printStderr)
            .flatMap(_ => printExit)
            .flatMap { _ =>
              val record = CommandRecord(
                text = text,
                directoryBefore = state.currentDir,
                directoryAfter = state.currentDir,
                exitCode = result.exitCode,
                stdout = result.stdout,
                stderr = result.stderr,
                startTime = result.startTime,
                endTime = result.endTime,
                durationMillis = result.durationMillis,
                includeInReport = true
              )

              SessionLogic.record(state.session, record, state.skipNext) match
                case Right(updated) =>
                  IO.pure((state.copy(session = Some(updated), skipNext = false), true))
                case Left(_) =>
                  IO.pure((state, true))
            }
      }

    case Help =>
      ui.println(View.help.mkString("\n")).map(_ => (state, true))

    case Exit =>
      IO.pure((state, false))

private def startNewSession(
                             state: AppState,
                             name: Option[String],
                             ui: Ui,
                             clock: Clock
                           ): IO[AppState] =
  clock.now().flatMap { now =>
    val session = SessionLogic.newSession(
      name = name.getOrElse(""),
      startTime = now,
      rootDir = state.currentDir,
      shell = state.config.shell,
      profile = state.config.defaultProfile
    )
    ui.println(s"Сессия начата: ${session.name}")
      .map(_ => state.copy(session = Some(session)))
  }

private def endSession(state: AppState, ui: Ui, clock: Clock): IO[AppState] =
  clock.now().flatMap { now =>
    SessionLogic.finish(state.session, state.config.rules, now) match
      case Left(error) =>
        ui.println(Messages.sessionError(error)).map(_ => state)
      case Right(finished) =>
        val warnings = finished.warnings.foldLeft(IO.pure(())) { (acc, warning) =>
          acc.flatMap(_ => ui.println(s"Предупреждение: $warning"))
        }
        val fileName = SessionLogic.slug(finished.session.name) + ".md"

        warnings
          .flatMap(_ => ui.println("Сессия завершена."))
          .flatMap { _ =>
            persistReport(
              state.config.reportDirectory,
              fileName,
              finished.text,
              path => s"Отчёт сохранён: ${path.toString}",
              ui
            )
          }
          .map(_ => state.copy(session = None))
  }

// Общий помощник сохранения отчёта: пишет файл и печатает результат.
private def persistReport(
                           directory: String,
                           fileName: String,
                           text: String,
                           successMessage: Path => String,
                           ui: Ui
                         ): IO[Unit] =
  Storage.saveReport(directory, fileName, text)
    // Работаем с левой частью Either — с ошибкой.
    .map(_.left.map(AppStorage.apply))
    .flatMap {
      case Left(error) => ui.println(Messages.appError(error))
      case Right(path) => ui.println(successMessage(path))
    }

private def warnIfOutsideRoot(state: AppState, ui: Ui): IO[Unit] =
  state.session
    .filter(session => !SessionLogic.isInsideRoot(session, state.currentDir))
    .map { _ =>
      ui.println("Предупреждение: текущий каталог находится вне корневого каталога сессии.")
        .flatMap(_ => ui.println("В отчёте будет использован абсолютный путь."))
    }
    .getOrElse(IO.pure(()))

private def loadConfig(ui: Ui): IO[AppConfig] =
  Storage.loadConfig(Paths.get("config.json")).flatMap {
    case Right(config) =>
      ui.println(s"Конфигурация загружена: ${config.rules.size} правил, профиль '${config.defaultProfile}'.")
        .map(_ => config)
    case Left(error) =>
      ui.println(s"Внимание: ${Messages.storageError(error)}")
        .flatMap(_ => ui.println("Будут использованы настройки по умолчанию."))
        .map(_ => AppConfig.default)
  }

private def currentDirectory(): IO[String] =
  IO.delay {
    try Paths.get(".").toRealPath().toString
    catch
      case NonFatal(_) => Paths.get(".").toAbsolutePath.normalize().toString
  }
