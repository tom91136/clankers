package net.kurobako.clankers.backend

import cats.effect.IO
import cats.syntax.all.*
import fs2.io.file.Path
import java.time.Instant
import java.time.ZoneOffset
import java.time.temporal.ChronoUnit
import net.kurobako.clankers.shared.*
import scala.concurrent.duration.*
import scala.util.Try
import upickle.default.*
import upickle.implicits.key

object OpenCodeAgent extends Agent {
  import Agent.*

  private case class Metadata(email: Option[String] = None) derives ReadWriter

  private case class Secret(
      @key("type") kind: Option[String] = None,
      key: Option[String] = None,
      metadata: Option[Metadata] = None
  ) derives ReadWriter

  @SuppressWarnings(Array("bonsai:unselected-field"))
  private case class Credential(
      id: Option[String] = None,
      integrationID: Option[String] = None,
      label: Option[String] = None,
      active: Option[Boolean] = None,
      value: Option[Secret] = None
  ) derives ReadWriter

  private case class Failure(message: Option[String] = None) derives ReadWriter

  private case class Part(text: Option[String] = None) derives ReadWriter

  private case class Event(
      @key("type") kind: Option[String] = None,
      error: Option[Failure] = None,
      part: Option[Part] = None
  ) derives ReadWriter

  private case class GoWindow(percent: Option[Double] = None, resetsAt: Option[String] = None) derives ReadWriter

  private case class GoUsage(
      rolling: Option[GoWindow] = None,
      weekly: Option[GoWindow] = None,
      monthly: Option[GoWindow] = None
  ) derives ReadWriter

  private case class GoReply(usage: Option[GoUsage] = None) derives ReadWriter

  override val provider: Provider   = Provider.OpenCode
  override val title: String        = "OpenCode"
  override val binaryName: String   = "opencode"
  override val defaultModel: String = "opencode/deepseek-v4.1-flash-free#low"

  private val Standalone    = "--standalone"
  private val GoIntegration = "opencode-go"
  private val GoPool        = "go"
  private val GoModel       = "opencode-go/deepseek-v4.1-flash#low"
  private val FreePool      = "free"
  private val GoUsageUrl    = "https://opencode.ai/zen/go/v1/usage"

  private val ConsoleIntegration = "opencode"
  private val ConsoleUrl         = """https://opencode\.ai/\S+""".r
  private val ConsoleCode        = """Enter code:\s*(\S+)""".r

  private val GoPools: List[(GoUsage => Option[GoWindow], String, Instant => Long)] = List(
    (_.rolling, GoPool, _ => SessionWindowMinutes),
    (_.weekly, s"$GoPool-weekly", _ => WeeklyWindowMinutes),
    (_.monthly, s"$GoPool-monthly", calendarMonthMinutes(_))
  )

  override val untrackedPools: Set[String] = Set(FreePool)

  override def seedPools(account: Account): List[QuotaPool] = List(
    primaryPool(account, FreePool, "OpenCode Free", SessionWindowMinutes),
    QuotaPool(GoPool, "OpenCode Go (5-Hour Limit)", GoModel, autoKickEnabled = account.autoKickEnabled)
  )

  private def dataHome(profileDir: Path): Path = profileDir / ".local" / "share"

  override def configDir(profileDir: Path): Path = dataHome(profileDir) / "opencode"

  override protected def profileEnv(profileDir: Path): Map[String, String] =
    Map("XDG_DATA_HOME" -> dataHome(profileDir).toString, "XDG_CONFIG_HOME" -> (profileDir / ".config").toString)

  override def getAuthStatus(account: Account, profileDir: Path): IO[AuthStatusResponse] =
    checkAuth(account, profileDir) { cli =>
      val command = cli.inProfile("auth", "export", Standalone)
      ProcessRunner.run(command, timeout = 30.seconds).map { res =>
        val stored = credentials(res.stdout)
        val go     = stored.exists(_.integrationID.contains(GoIntegration))
        authStatus(
          account,
          profileDir,
          Map("status" -> (if (stored.nonEmpty) "Connected" else "No stored credentials")),
          loggedIn = stored.nonEmpty,
          user = stored.flatMap(_.value).flatMap(_.metadata).flatMap(_.email).headOption,
          subscriptionTier = Option.when(go)("Go"),
          authMethod = Option.when(go)(AuthKind.ApiKey).orElse(Option.when(stored.nonEmpty)(AuthKind.Account))
        )
      }
    }

  override def executeKick(account: Account, profileDir: Path, prompt: String, model: String): IO[KickResult] =
    kick(account, profileDir)(_.inProfile("run", Standalone, "-m", model, "--format", "json", prompt)) { (res, out) =>
      val events = jsonLines[Event](out)
      val error  = events.filter(_.kind.contains("error")).flatMap(_.error).flatMap(_.message).headOption
      if (res.exitCode == 0 && error.isEmpty) {
        val text = events.filter(_.kind.contains("text")).flatMap(_.part).flatMap(_.text).mkString
        KickResult(text.take(300))
      } else failedKick(res, out, error)
    }

  private def credentials(exported: String): List[Credential] =
    decode[List[Credential]](exported).toList.flatten

  private def activeGoKey(exported: String): Option[String] =
    credentials(exported)
      .find(c => c.integrationID.contains(GoIntegration) && c.active.contains(true))
      .flatMap(_.value)
      .flatMap(_.key)

  private def calendarMonthMinutes(reset: Instant): Long = {
    val end = reset.atZone(ZoneOffset.UTC)
    ChronoUnit.MINUTES.between(end.minusMonths(1), end)
  }

  def parseGoUsage(body: String, account: Account): List[PoolUsage] = {
    val usage = decode[GoReply](body).flatMap(_.usage)
    val model = pools(account).find(_.id == GoPool).map(_.model)
    for {
      (select, poolId, length) <- GoPools
      window                   <- usage.flatMap(select).toList
      used                     <- window.percent.toList
      resetAt                  <- window.resetsAt.flatMap(s => Try(Instant.parse(s)).toOption).toList
    } yield {
      val minutes = length(resetAt)
      PoolUsage(
        poolId = poolId,
        poolName = s"OpenCode Go ${windowLabel(minutes)} limit",
        windowResetAtEpochMs = resetAt.toEpochMilli,
        remainingFraction = remainingOf(used),
        windowMinutes = minutes,
        autoKickEnabled = poolId == GoPool && account.autoKickEnabled,
        model = model
      )
    }
  }

  private def fetchGoUsage(key: String, account: Account): IO[List[PoolUsage]] =
    ProcessRunner.httpGet(GoUsageUrl, List(s"Authorization: Bearer $key")).map(parseGoUsage(_, account))

  override def discoverUsage(account: Account, profileDir: Path): IO[List[PoolUsage]] =
    cliFor(account, profileDir) match {
      case None      => IO.pure(Nil)
      case Some(cli) =>
        val command = cli.inProfile("auth", "export", Standalone, GoIntegration)
        ProcessRunner.run(command, timeout = 30.seconds).flatMap { exported =>
          activeGoKey(exported.stdout) match {
            case Some(key) => fetchGoUsage(key, account)
            case None      => IO.pure(Nil)
          }
        }.handleError(_ => Nil)
    }

  override protected def secretInstructions: String = "Paste your OpenCode Go API key."

  override protected def browserLogin(cli: Cli): Option[ProcessRunner.Command] =
    Some(cli.inProfile("auth", "login", ConsoleIntegration, "--method", "device", Standalone))

  override protected def loginPrompt(output: String): Option[Prompt] =
    for {
      url  <- ConsoleUrl.findFirstIn(output)
      code <- ConsoleCode.findFirstMatchIn(output)
    } yield Prompt(url, Some(code.group(1)))

  override def signInMethods(auth: AuthState): List[AuthMethod] =
    if (!auth.loggedIn) List(AuthMethod.DeviceCode, AuthMethod.ApiKey)
    else if (auth.subscriptionTier.isEmpty) List(AuthMethod.ApiKey)
    else Nil

  override protected def submitCredentials(
      account: Account,
      profileDir: Path,
      req: AuthSubmitRequest
  ): IO[ApiMessage] =
    req.apiKey.orElse(req.token).map(_.trim).filter(_.nonEmpty) match {
      case None      => IO.pure(ApiMessage("No apiKey provided in request body", success = false))
      case Some(key) =>
        cliFor(account, profileDir) match {
          case None      => IO.pure(ApiMessage(s"$title CLI ($binaryName) not found", success = false))
          case Some(cli) => replaceGoKey(cli, key)
        }
    }

  // an import never activates a key while another one is stored, so the old ones go once the new one is in
  private def replaceGoKey(cli: Cli, key: String): IO[ApiMessage] = {
    def auth(args: List[String], stdin: String = "") =
      ProcessRunner.run(cli.inProfile("auth" :: args ::: List(Standalone)*), stdin, timeout = 30.seconds)
    for {
      exported <- auth(List("export", GoIntegration))
      now      <- IO.realTime.map(_.toMillis)
      added = Credential(
        id = Some(s"cred_clankers_go_$now"),
        integrationID = Some(GoIntegration),
        label = Some("OpenCode Go"),
        active = Some(true),
        value = Some(Secret(kind = Some("key"), key = Some(key)))
      )
      imported <- auth(List("import"), write(List(added)))
      previous = credentials(exported.stdout).flatMap(_.id)
      _ <- previous.traverse_(id => auth(List("logout", GoIntegration, id))).whenA(imported.exitCode == 0)
    } yield
      if (imported.exitCode == 0) ApiMessage(s"Added the OpenCode Go key to ${cli.account.id}")
      else ApiMessage(s"Could not add the key: ${imported.output.take(200)}", success = false)
  }

  override protected def signOut(account: Account, profileDir: Path): IO[Unit] =
    List("auth.json", "opencode.db", "opencode.db-shm", "opencode.db-wal")
      .traverse_(name => deleteQuietly(configDir(profileDir) / name))

  override def importHostCredentials(account: Account, profileDir: Path): IO[Unit] =
    cliFor(account, profileDir).traverse_ { cli =>
      val export_ = ProcessRunner.Command(cli.bin.toString, List("auth", "export", Standalone))
      ProcessRunner.run(export_, timeout = 30.seconds).flatMap { exported =>
        val command = cli.inProfile("auth", "import", Standalone)
        ProcessRunner.run(command, stdin = exported.stdout, timeout = 30.seconds)
          .whenA(exported.exitCode == 0 && !exported.stdout.isBlank)
      }
    }
}
