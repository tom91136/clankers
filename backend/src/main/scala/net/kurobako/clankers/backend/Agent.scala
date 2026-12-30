package net.kurobako.clankers.backend

import cats.effect.IO
import cats.effect.Ref
import cats.syntax.all.*
import fs2.io.file.CopyFlag
import fs2.io.file.CopyFlags
import fs2.io.file.Files
import fs2.io.file.Path
import java.io.File
import java.time.Instant
import java.time.OffsetDateTime
import java.time.YearMonth
import java.time.temporal.ChronoUnit
import net.kurobako.clankers.shared.*
import scala.concurrent.duration.*
import scala.util.Try
import scribe.cats.io
import upickle.default.*
import upickle.implicits.key

object Agent {

  case class KickResult(
      responseSnippet: String,
      durationMs: Long = 0L,
      tokenUsage: Option[TokenUsage] = None,
      error: Option[String] = None
  ) {
    def success: Boolean = error.isEmpty
  }

  val ClockToleranceMs: Long = 120000L

  case class PoolUsage(
      poolId: String,
      poolName: String,
      windowResetAtEpochMs: Long,
      remainingFraction: Double,
      windowMinutes: Long = SessionWindowMinutes,
      autoKickEnabled: Boolean = true,
      model: Option[String] = None,
      spend: Option[TokenSpend] = None
  ) {
    // an unstarted window reports its reset as one full window from each read, so the reset moves with the clock
    def notStarted(nowMs: Long): Boolean =
      spend.isEmpty && remainingFraction >= 1.0 &&
        windowResetAtEpochMs >= nowMs + windowMinutes * 60000L - ClockToleranceMs
  }

  case class Period(start: Instant, end: Instant)

  def monthlyPeriod(anchor: OffsetDateTime, nowMs: Long): Period = {
    val now                       = Instant.ofEpochMilli(nowMs).atOffset(anchor.getOffset)
    val months                    = ChronoUnit.MONTHS.between(YearMonth.from(anchor), YearMonth.from(now))
    val completed                 = if (anchor.plusMonths(months).isAfter(now)) months - 1 else months
    def renewal(n: Long): Instant = anchor.plusMonths(n).toInstant
    Period(renewal(completed), renewal(completed + 1))
  }

  def windowLabel(minutes: Long): String =
    if (minutes >= 28L * 1440L && minutes <= 31L * 1440L) "1mo"
    else if (minutes % WeeklyWindowMinutes == 0L) s"${minutes / WeeklyWindowMinutes}wk"
    else if (minutes % 1440L == 0L) s"${minutes / 1440L}d"
    else if (minutes % 60L == 0L) s"${minutes / 60L}hr"
    else s"${minutes}m"

  def remainingOf(usedPercent: Double): Double = (100.0 - usedPercent).max(0.0) / 100.0

  case class ReportedTokens(
      @key("input_tokens") input: Option[Long] = None,
      @key("output_tokens") output: Option[Long] = None,
      @key("total_tokens") total: Option[Long] = None
  ) derives ReadWriter

  trait CliReply {
    def text: Option[String]
    def usage: Option[ReportedTokens]
    def costUSD: Option[Double]
  }

  def decode[A: Reader](json: String): Option[A] = Try(read[A](json)).toOption.flatMap(Option(_))

  def jsonLines[A: Reader](out: String): List[A] = out.linesIterator.flatMap(decode[A](_)).toList

  def jsonReply[A <: CliReply: Reader](out: String): KickResult =
    decode[A](out).fold(KickResult(out.take(300))) { reply =>
      KickResult(reply.text.getOrElse(out).take(300), tokenUsage = Some(tokenUsage(reply)))
    }

  private def tokenUsage(reply: CliReply): TokenUsage = {
    val input  = reply.usage.flatMap(_.input).getOrElse(0L)
    val output = reply.usage.flatMap(_.output).getOrElse(0L)
    TokenUsage(input, output, reply.usage.flatMap(_.total).getOrElse(input + output), reply.costUSD)
  }

  def failedKick(result: ProcessRunner.Result, output: String, reason: Option[String] = None): KickResult =
    KickResult(output.take(300), error = Some(s"Exit code ${result.exitCode}: ${reason.getOrElse(output.take(200))}"))

  case class Prompt(url: String, userCode: Option[String] = None)

  case class SignIn(response: AuthStartResponse, completion: Option[IO[Boolean]] = None)

  private def failureLine(output: String): String = {
    val lines = output.linesIterator.map(_.trim).filter(l => l.nonEmpty && !l.startsWith("Paste code")).toList
    lines.find(_.toLowerCase.startsWith("error")).orElse(lines.lastOption).getOrElse("no response")
  }
}

trait Agent {
  import Agent.*

  def provider: Provider
  def title: String
  def binaryName: String
  def defaultModel: String
  def seedPools(account: Account): List[QuotaPool]
  def untrackedPools: Set[String] = Set.empty

  def configDir(profileDir: Path): Path
  protected def profileEnv(profileDir: Path): Map[String, String]

  def getAuthStatus(account: Account, profileDir: Path): IO[AuthStatusResponse]
  def executeKick(account: Account, profileDir: Path, prompt: String, model: String): IO[KickResult]
  def discoverUsage(account: Account, profileDir: Path): IO[List[PoolUsage]]
  def importHostCredentials(account: Account, profileDir: Path): IO[Unit]

  protected def browserLogin(cli: Cli): Option[ProcessRunner.Command] = None
  protected def loginPrompt(output: String): Option[Prompt]           = None
  protected def loginLifetime: FiniteDuration                         = 10.minutes
  protected def codeInstructions: String                              = "Sign in, then paste the code shown."
  protected def secretInstructions: String                            = s"Paste your $title API key or token."
  protected def submitCredentials(account: Account, profileDir: Path, req: AuthSubmitRequest): IO[ApiMessage]
  protected def signOut(account: Account, profileDir: Path): IO[Unit]

  def signInMethods(auth: AuthState): List[AuthMethod] =
    if (auth.loggedIn) Nil else List(AuthMethod.Interactive)

  private val logins = Ref.unsafe[IO, Map[String, ProcessRunner.Interactive[Prompt]]](Map.empty)

  private def takeLogin(account: Account): IO[Option[ProcessRunner.Interactive[Prompt]]] =
    logins.getAndUpdate(_ - account.id).map(_.get(account.id))

  private def answer(
      account: Account,
      method: AuthMethod,
      step: AuthStep,
      instructions: String,
      prompt: Option[Prompt] = None
  ): AuthStartResponse =
    AuthStartResponse(account.id, provider, method, step, instructions, prompt.map(_.url), prompt.flatMap(_.userCode))

  final def startAuth(account: Account, profileDir: Path, req: AuthStartRequest): IO[SignIn] =
    req.method match {
      case AuthMethod.ApiKey | AuthMethod.TokenInjection | AuthMethod.SessionCookie =>
        IO.pure(SignIn(answer(account, req.method, AuthStep.PasteSecret, secretInstructions)))
      case AuthMethod.DeviceCode | AuthMethod.Interactive => beginLogin(account, profileDir, req.method)
    }

  private def beginLogin(account: Account, profileDir: Path, method: AuthMethod): IO[SignIn] = {
    def failed(why: String) = SignIn(answer(account, method, AuthStep.Failed, why))
    cliFor(account, profileDir).map(browserLogin(_)) match {
      case None                => IO.pure(failed(s"$title CLI ($binaryName) not found"))
      case Some(None)          => IO.pure(failed(s"$title has no browser sign-in, add an API key instead"))
      case Some(Some(command)) =>
        Files[IO].createDirectories(configDir(profileDir)) >> takeLogin(account).flatMap(_.traverse_(_.close)) >>
          ProcessRunner.startInteractive(command, loginLifetime)(loginPrompt(_)).flatMap {
            case Left(error)    => IO.pure(failed(s"Could not start sign-in: $error"))
            case Right(session) => logins.update(_.updated(account.id, session)).as(started(account, method, session))
          }.handleError(e => failed(s"Could not start sign-in: ${e.getMessage}"))
    }
  }

  private def started(account: Account, method: AuthMethod, session: ProcessRunner.Interactive[Prompt]): SignIn =
    session.prompt.userCode match {
      case None =>
        SignIn(answer(account, method, AuthStep.PasteCode, codeInstructions, Some(session.prompt)))
      case Some(_) =>
        val instructions = "Open the page and enter this code."
        val completion   = session.result.get.map(_.exitCode == 0).timeoutTo(loginLifetime, IO.pure(false))
        SignIn(answer(account, method, AuthStep.ShowCode, instructions, Some(session.prompt)), Some(completion))
    }

  final def submitAuth(account: Account, profileDir: Path, req: AuthSubmitRequest): IO[ApiMessage] =
    req.confirmationCode.map(_.trim).filter(_.nonEmpty) match {
      case Some(code) => finishLogin(account, code)
      case None       => submitCredentials(account, profileDir, req)
    }

  private def finishLogin(account: Account, code: String): IO[ApiMessage] =
    takeLogin(account).flatMap {
      case None          => IO.pure(ApiMessage("No sign-in in progress, start again", success = false))
      case Some(session) =>
        val unanswered = IO.pure(ProcessRunner.Result(124, "", ""))
        (session.send(code) >> session.result.get.timeoutTo(45.seconds, unanswered)).guarantee(session.close).map { r =>
          if (r.exitCode == 0) ApiMessage(s"Signed in ${account.id}")
          else ApiMessage(s"Sign-in failed: ${failureLine(r.stdout)}", success = false)
        }
    }

  final def logout(account: Account, profileDir: Path): IO[ApiMessage] =
    takeLogin(account).flatMap(_.traverse_(_.close)) >> signOut(account, profileDir)
      .as(ApiMessage(s"Logged out $title account ${account.id}"))

  final def pools(account: Account): List[QuotaPool] =
    if (account.pools.nonEmpty) account.pools else seedPools(account)

  final def kickModel(account: Account): String = account.kickModel.getOrElse(defaultModel)

  protected def primaryPool(account: Account, id: String, name: String, windowMinutes: Long): QuotaPool =
    QuotaPool(id, name, kickModel(account), windowMinutes, autoKickEnabled = account.autoKickEnabled)

  def resolveBinary(): Option[Path] = {
    val pathDirs     = sys.env.getOrElse("PATH", "").split(":").filter(_.nonEmpty).toList
    val home         = hostHome.toString
    val fallbackDirs = List(s"$home/.local/bin", "/usr/local/bin", "/usr/bin", "/bin")
    (pathDirs ++ fallbackDirs).distinct
      .map(d => File(d, binaryName))
      .find(f => f.exists() && f.canExecute() && !f.isDirectory)
      .map(f => Path(f.getAbsolutePath))
  }

  def buildEnv(account: Account, profileDir: Path): Map[String, String] =
    sys.env ++ profileEnv(profileDir).updated("HOME", profileDir.toString) ++ account.customEnv

  protected case class Cli(bin: Path, account: Account, profileDir: Path) {
    def apply(args: String*): ProcessRunner.Command =
      ProcessRunner.Command(bin.toString, args.toList, buildEnv(account, profileDir))

    def inProfile(args: String*): ProcessRunner.Command = apply(args*).in(profileDir)
  }

  protected def cliFor(account: Account, profileDir: Path): Option[Cli] =
    resolveBinary().map(Cli(_, account, profileDir))

  protected def authStatus(
      account: Account,
      profileDir: Path,
      details: Map[String, String],
      loggedIn: Boolean = false,
      user: Option[String] = None,
      subscriptionTier: Option[String] = None,
      authMethod: Option[AuthKind] = None
  ): AuthStatusResponse =
    AuthStatusResponse(
      accountId = account.id,
      provider = provider,
      loggedIn = loggedIn,
      user = user,
      subscriptionTier = subscriptionTier,
      authMethod = authMethod,
      configDir = configDir(profileDir).toString,
      rawDetails = details
    )

  protected def authFailed(account: Account, profileDir: Path)(e: Throwable): AuthStatusResponse =
    authStatus(account, profileDir, Map("exception" -> e.getMessage))

  protected def checkAuth(account: Account, profileDir: Path)(
      read: Cli => IO[AuthStatusResponse]
  ): IO[AuthStatusResponse] =
    cliFor(account, profileDir) match {
      case None =>
        val error = s"$title CLI ($binaryName) not found in PATH"
        IO.pure(authStatus(account, profileDir, Map("error" -> error)))
      case Some(cli) => read(cli).handleError(authFailed(account, profileDir)(_))
    }

  protected def kick(account: Account, profileDir: Path)(command: Cli => ProcessRunner.Command)(
      reply: (ProcessRunner.Result, String) => KickResult
  ): IO[KickResult] =
    cliFor(account, profileDir) match {
      case None      => IO.pure(KickResult("", error = Some(s"$title binary '$binaryName' not found")))
      case Some(cli) =>
        ProcessRunner.run(command(cli))
          .map(res => reply(res, res.output))
          .handleError(e => KickResult("", error = Some(s"Kick execution failed: ${e.getMessage}")))
          .timed
          .map((took, result) => result.copy(durationMs = took.toMillis))
    }

  protected def importingWhenSignedOut(account: Account, profileDir: Path, loggedIn: IO[Boolean])(
      read: IO[List[PoolUsage]]
  ): IO[List[PoolUsage]] =
    read.flatMap {
      case Nil   => loggedIn.ifM(IO.pure(Nil), importHostCredentials(account, profileDir) >> read)
      case pools => IO.pure(pools)
    }

  protected def hostHome: Path = Path(sys.env.getOrElse("HOME", "/root"))

  protected def writeText(path: Path, content: String): IO[Unit] =
    path.parent.traverse_(Files[IO].createDirectories(_)) >>
      fs2.Stream.emit(content).through(Files[IO].writeUtf8(path)).compile.drain

  protected def deleteQuietly(path: Path): IO[Unit] =
    Files[IO].deleteIfExists(path).void.handleErrorWith(e => io.warn(s"Could not delete $path: ${e.getMessage}"))

  protected def copyIfExists(source: Path, target: Path): IO[Unit] =
    Files[IO].exists(source).ifM(
      target.parent.traverse_(Files[IO].createDirectories(_)) >>
        Files[IO].copy(source, target, CopyFlags(CopyFlag.ReplaceExisting)),
      IO.unit
    ).handleErrorWith(e => io.warn(s"Could not copy $source: ${e.getMessage}"))

  protected def importFromHome(profileDir: Path, files: String*): IO[Unit] =
    Files[IO].createDirectories(configDir(profileDir)) >>
      files.toList.traverse_(file => copyIfExists(hostHome / file, profileDir / file))
}
