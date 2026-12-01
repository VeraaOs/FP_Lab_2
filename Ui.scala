import scala.io.StdIn
import scala.util.Try

// Пункт меню хранит значение, которое нужно вернуть при выборе.
// Номер пункта не хранится: он печатается по порядку.
case class MenuOption[A](text: String, value: A)

// Весь ввод-вывод приложения спрятан за этим интерфейсом.
// Методы не выполняют эффект сразу, а возвращают его описание в IO.
// В тестах можно подставить реализацию без консоли.
trait Ui:
  def print(text: String): IO[Unit]
  def println(text: String): IO[Unit]
  def readLine(prompt: String): IO[Option[String]]
  def choose[A](prompt: String, options: Seq[MenuOption[A]]): IO[Option[A]]

object ConsoleUi extends Ui:
  def print(text: String): IO[Unit] =
    IO.delay(Predef.print(text))

  def println(text: String): IO[Unit] =
    IO.delay(Predef.println(text))

  def readLine(prompt: String): IO[Option[String]] =
    IO.delay {
      Predef.print(prompt)
      Option(StdIn.readLine())
    }

  // Печатает меню и возвращает значение выбранного пункта
  // None — если ввод пустой, не число, вне диапазона или был EOF (Ctrl+D)
  def choose[A](prompt: String, options: Seq[MenuOption[A]]): IO[Option[A]] =
    val text = options.zipWithIndex.map { case (option, index) =>
      s"${index + 1}) ${option.text}"
    }.mkString("\n")
    println(text)
      // readLine возвращает Option: None при EOF (Ctrl+D)
      .flatMap(_ => readLine(prompt))
      .map { raw =>
        raw.flatMap { line =>
          // trim убирает пробелы по краям, toIntOption даёт Some(n) или None без исключений
          line.trim.toIntOption
            // Переводим номер с 1 на индекс с 0; lift безопасно проверяет диапазон
            // для 0 или слишком большого числа вернёт None
            .flatMap(number => Try(options(number -1)).toOption)
            // Достаём значение пункта; map, потому что value — обычное значение, а не Option
            .map(_.value)
        }
      }
