import java.time.LocalDateTime
import java.time.format.DateTimeFormatter

// Время передаётся в бизнес-логику снаружи
// Теперь получение времени - это IO: эффект выполнится только при run()

trait Clock:
  def now(): IO[String]
  def millis(): IO[Long]

object SystemClock extends Clock:
  private val formatter = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss")

  def now(): IO[String] =
    IO.delay(LocalDateTime.now().format(formatter))

  def millis(): IO[Long] =
    IO.delay(System.currentTimeMillis())
