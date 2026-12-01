import java.io.File
import scala.sys.process.*
import scala.util.control.NonFatal

case class ShellResult(
                        exitCode: Int,
                        stdout: String,
                        stderr: String,
                        startTime: String,
                        endTime: String,
                        durationMillis: Long
                      )

// Интеграция с внешним миром: запуск команд и проверка каталогов.
// Запуск процесса и работа с файловой системой — эффекты
object Shell:
  private case class RawResult(exitCode: Int, stdout: String, stderr: String)

  def run(
           command: String,
           directory: String,
           shell: String,
           clock: Clock
         ): IO[Either[ShellError, ShellResult]] =
    // Явная запись без for: каждый шаг, возвращающий IO, соединяется fla1tMap,
    // а последний шаг — map, потому что там получается обычное значение.
    clock.millis().flatMap { startedAt =>
      clock.now().flatMap { startTime =>
        runProcess(command, directory, shell).flatMap { raw =>
          clock.millis().flatMap { endedAt =>
            clock.now().map { endTime =>
              // raw — это Either, поэтому raw.map — это Either.map, а не IO.map.
              raw.map { result =>
                ShellResult(
                  exitCode = result.exitCode,
                  stdout = result.stdout,
                  stderr = result.stderr,
                  startTime = startTime,
                  endTime = endTime,
                  durationMillis = endedAt - startedAt
                )
              }
            }
          }
        }
      }
    }

  private def runProcess(
                          command: String,
                          directory: String,
                          shell: String
                        ): IO[Either[ShellError, RawResult]] =
    IO.delay[Either[ShellError, RawResult]] {
      try
        val stdout = new StringBuilder
        val stderr = new StringBuilder

        val exitCode = Process(
          Seq(shell, "-c", command),
          new File(directory)
        ).!(ProcessLogger(
          line => { stdout.append(line).append("\n"); () },
          line => { stderr.append(line).append("\n"); () }
        ))

        Right(RawResult(exitCode, stdout.toString.trim, stderr.toString.trim))
      catch
        case NonFatal(e) => Left(ExecutionFailed(reason(e)))
    }

  def resolveDirectory(currentDir: String, target: String): IO[Either[ShellError, String]] =
    IO.delay[Either[ShellError, String]] {
      try
        val home = System.getProperty("user.home")
        val targetPath =
          if target == "~" then home
          else if target.startsWith("~/") then home + "/" + target.drop(2)
          else if target.startsWith("/") then target
          else currentDir + "/" + target

        val file = new File(targetPath).getCanonicalFile
        if file.isDirectory then Right(file.getAbsolutePath)
        else Left(DirectoryNotFound(target))
      catch
        case e:Exception => Left(DirectoryNotFound(target))
    }

  private def reason(e: Throwable): String =
    Option(e.getMessage).filter(_.nonEmpty).getOrElse(e.getClass.getSimpleName)
