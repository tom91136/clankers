package net.kurobako.clankers.backend

import cats.effect.Deferred
import cats.effect.IO
import cats.effect.Ref
import cats.effect.std.Queue
import cats.syntax.all.*
import fs2.io.file.Path
import fs2.io.process.ProcessBuilder
import java.util.concurrent.TimeoutException
import scala.concurrent.duration.*
import scala.util.control.NonFatal
import scribe.cats.io

object ProcessRunner {

  case class Command(
      program: String,
      args: List[String],
      env: Map[String, String] = Map.empty,
      cwd: Option[Path] = None
  ) {
    def in(dir: Path): Command = copy(cwd = Some(dir))

    def withEnv(name: String, value: String): Command = copy(env = env.updated(name, value))

    private[ProcessRunner] def builder: ProcessBuilder = {
      val base = ProcessBuilder(program, args).withExtraEnv(env)
      cwd.fold(base)(base.withWorkingDirectory(_))
    }
  }

  case class Result(exitCode: Int, stdout: String, stderr: String) {
    def output: String = (if (stdout.nonEmpty) stdout else stderr).trim
  }

  class Interactive[A](
      val prompt: A,
      input: Queue[IO, String],
      val result: Deferred[IO, Result],
      val close: IO[Unit]
  ) {
    def send(line: String): IO[Unit] = input.offer(line + "\n")
  }

  private def ignoredStdin(e: Throwable): IO[Unit] = io.debug(s"Process stopped reading stdin: ${e.getMessage}")

  private val TerminalEscape = "\u001B\\[[0-9;?]*[ -/]*[@-~]".r

  def startInteractive[A](command: Command, lifetime: FiniteDuration, promptTimeout: FiniteDuration = 20.seconds)(
      prompt: String => Option[A]
  ): IO[Either[String, Interactive[A]]] =
    for {
      input   <- Queue.unbounded[IO, String]
      result  <- Deferred[IO, Result]
      found   <- Deferred[IO, A]
      out     <- Ref.of[IO, String]("")
      closed  <- Ref.of[IO, Boolean](false)
      spawned <- command.builder.spawn[IO].allocated
      (proc, release) = spawned
      pump <- fs2.Stream.fromQueueUnterminated(input)
        .through(fs2.text.utf8.encode)
        .through(proc.stdin)
        .compile
        .drain
        .handleErrorWith(ignoredStdin(_))
        .start
      close   = closed.getAndSet(true).flatMap(done => if (done) IO.unit else pump.cancel >> release)
      watched = (bytes: fs2.Stream[IO, Byte]) =>
        bytes.through(fs2.text.utf8.decode).through(fs2.text.lines).evalMap { line =>
          out.updateAndGet(_ + TerminalEscape.replaceAllIn(line, "") + "\n")
            .flatMap(seen => prompt(seen).traverse_(found.complete(_)))
        }.compile.drain
      _ <- (watched(proc.stdout).both(watched(proc.stderr)) >> proc.exitValue)
        .flatMap(code => out.get.flatMap(o => result.complete(Result(code, o, ""))))
        .guarantee(close)
        .start
      _       <- IO.race(IO.sleep(lifetime), result.get).flatMap(_.fold(_ => close, _ => IO.unit)).start
      first   <- IO.race(IO.sleep(promptTimeout), IO.race(found.get, result.get))
      session <- first match {
        case Right(Left(asked)) => IO.pure(Right(Interactive(asked, input, result, close)))
        case Right(Right(r))    => close.as(Left(r.stdout.trim.take(300)))
        case Left(_)            => close.as(Left("Timed out waiting for the sign-in prompt"))
      }
    } yield session

  def run(command: Command, stdin: String = "", timeout: FiniteDuration = 45.seconds): IO[Result] = {
    val execution = command.builder.spawn[IO].use { proc =>
      val feedStdin = fs2.Stream.emit(stdin)
        .through(fs2.text.utf8.encode)
        .through(proc.stdin)
        .compile
        .drain
        .handleErrorWith(ignoredStdin(_))
        .start
        .void
      (for {
        outFiber <- proc.stdout.through(fs2.text.utf8.decode).compile.string.start
        errFiber <- proc.stderr.through(fs2.text.utf8.decode).compile.string.start
        _        <- feedStdin
        out      <- outFiber.joinWithNever
        err      <- errFiber.joinWithNever
        code     <- proc.exitValue
      } yield Result(code, out, err)).timeout(timeout)
    }
    execution.handleErrorWith {
      case _: TimeoutException => IO.pure(Result(124, "", s"Command timed out after ${timeout.toSeconds}s"))
      case NonFatal(e)         => IO.pure(Result(1, "", s"Execution failed: ${e.getMessage}"))
    }
  }

  // Scala Native leaks stdin pipes into children spawned meanwhile, so concurrent reads of stdin never see EOF
  def httpGet(url: String, headers: List[String]): IO[String] = {
    val named  = headers.zipWithIndex.map((header, i) => s"CLANKERS_HEADER_$i" -> header)
    val expand = named.flatMap((name, _) => List("--variable", s"%$name", "--expand-header", s"{{$name}}"))
    val args   = List("-fsS", "--max-time", "15", "-A", "clankers") ::: expand ::: List(url)
    run(Command("curl", args, named.toMap), timeout = 20.seconds).map(_.stdout)
  }

  // stdin stays open until the match, for servers that exit on EOF before replying
  def awaitLine(command: Command, stdin: String, timeout: FiniteDuration)(
      matches: String => Boolean
  ): IO[Option[String]] =
    command.builder.spawn[IO].use { proc =>
      val input = (fs2.Stream.emit(stdin).through(fs2.text.utf8.encode) ++ fs2.Stream.never[IO]).through(proc.stdin)
      proc.stdout.through(fs2.text.utf8.decode).through(fs2.text.lines)
        .find(matches)
        .concurrently(input)
        .concurrently(proc.stderr)
        .compile
        .last
    }.timeoutTo(timeout, IO.none).handleError(_ => None)
}
