// Преобразование типизированных ошибок в текст.
// Сами ошибки остаются данными, а не строками.

object Messages:
  def commandError(error: CommandError): String =
    error match
      case EmptyInput => "Пустая команда."
      case UnterminatedQuote(command) =>
        s"Незакрытая кавычка в команде '$command'."
      case MissingArgument(command) =>
        s"Не указан обязательный аргумент команды '$command'."

  def sessionError(error: SessionError): String =
    error match
      case NoActiveSession => "Нет активной сессии."

  def storageError(error: StorageError): String =
    error match
      case FileNotFound(path) =>
        s"Файл не найден: $path"
      case ReadFailed(path, reason) =>
        s"Не удалось прочитать $path: $reason"
      case InvalidConfig(path, reason) =>
        s"Некорректный конфигурационный файл $path: $reason"
      case WriteFailed(path, reason) =>
        s"Не удалось записать $path: $reason"

  def shellError(error: ShellError): String =
    error match
      case DirectoryNotFound(path) => s"Каталог не существует: $path"
      case ExecutionFailed(reason) => s"Не удалось выполнить команду: $reason"

  def appError(error: AppError): String =
    error match
      case AppStorage(inner) => storageError(inner)
