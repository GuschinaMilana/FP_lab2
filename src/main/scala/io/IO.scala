package function_programming_0.io

final case class IO[+A](unsafeRun: () => A) {

  def map[B](f: A => B): IO[B] =
    IO(() => f(unsafeRun()))

  def flatMap[B](f: A => IO[B]): IO[B] =
    IO(() => f(unsafeRun()).unsafeRun())
}

object IO {
  def pure[A](a: A): IO[A] =
    IO(() => a)

  val unit: IO[Unit] =
    pure(())

  def delay[A](thunk: => A): IO[A] =
    IO(() => thunk)

  def println(msg: String): IO[Unit] =
    delay(println(msg))

  def readLine: IO[String] =
    delay(scala.io.StdIn.readLine())

  def readLine(prompt: String): IO[String] =
    delay(scala.io.StdIn.readLine(prompt))
}
