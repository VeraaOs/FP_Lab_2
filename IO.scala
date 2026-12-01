// Pеализация IO.
// Значение IO описывает эффект, но не выполняет его.
// Эффект происходит только при вызове run().

final class IO[T](val run: () => T):
  def map[X](f: T => X): IO[X] =
    IO(() => f(run()))

  def flatMap[X](f: T => IO[X]): IO[X] =
    IO(() => f(run()).run())

object IO:
  // Готовое значение: эффекта нет, значение уже вычислено.
  def pure[T](value: T): IO[T] =
    IO(() => value)

  // Отложенное вычисление: выражение вычисляется при каждом run().
  def delay[T](value: => T): IO[T] =
    IO(() => value)
