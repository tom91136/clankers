package net.kurobako.clankers.backend

import cats.effect.IO
import cats.syntax.all.*
import fs2.io.file.Files
import fs2.io.file.Path
import java.time.Instant
import java.time.OffsetDateTime
import net.kurobako.clankers.shared.*
import scala.concurrent.duration.*
import scala.util.Try
import upickle.default.*
import upickle.implicits.key

object CommandCodeAgent extends CommandCodeAgent

/** Command Code (https://commandcode.ai), the `cmd` CLI from the `command-code` npm package.
  *
  * The CLI keeps its state in `~/.commandcode` and has no headless usage subcommand, so quota windows come from the
  * same HTTP API the CLI uses (`/v1/billing/credits`), authenticated with the key in `auth.json` (or
  * `COMMAND_CODE_API_KEY`).
  */
class CommandCodeAgent extends Agent {
  import Agent.*

  private case class Window(used: Option[Double] = None, cap: Option[Double] = None, resetAt: Option[Long] = None)
      derives ReadWriter

  private case class WindowLimits(
      limited: Option[Boolean] = None,
      fiveHour: Option[Window] = None,
      weekly: Option[Window] = None
  ) derives ReadWriter

  private case class Balance(
      monthlyCredits: Option[Double] = None,
      purchasedCredits: Option[Double] = None,
      freeCredits: Option[Double] = None
  ) derives ReadWriter

  private case class Credits(credits: Option[Balance] = None, windowLimits: Option[WindowLimits] = None)
      derives ReadWriter

  private case class StatusReply(
      authenticated: Option[Boolean] = None,
      user: Option[String] = None,
      provider: Option[String] = None,
      model: Option[String] = None,
      error: Option[String] = None
  ) derives ReadWriter

  private case class KickUsage(inputTokens: Option[Long] = None, outputTokens: Option[Long] = None)
      derives ReadWriter

  private case class KickLine(
      @key("type") kind: Option[String] = None,
      subtype: Option[String] = None,
      usage: Option[KickUsage] = None,
      finalText: Option[String] = None,
      error: Option[String] = None
  ) derives ReadWriter

  override val provider: Provider   = Provider.CommandCode
  override val title: String        = "Command Code"
  override val binaryName: String   = "command-code"
  override val defaultModel: String = "deepseek/deepseek-v4.1-flash"

  private val ApiBaseUrl   = "https://api.commandcode.ai"
  private val FiveHourPool = "default"
  private val WeeklyPool   = "weekly"
  private val MonthlyPool  = "monthly"

  private val LoginUrl = """https://commandcode\.ai/\S+""".r

  override def seedPools(account: Account): List[QuotaPool] = List(
    primaryPool(account, FiveHourPool, "Command Code 5-Hour Window", SessionWindowMinutes),
    QuotaPool(WeeklyPool, "Command Code Weekly Limit", kickModel(account), WeeklyWindowMinutes, autoKickEnabled = false)
  )

  override def configDir(profileDir: Path): Path = profileDir / ".commandcode"

  override protected def profileEnv(profileDir: Path): Map[String, String] =
    Map("COMMANDCODE_SKIP_UPDATES" -> "1")

  private def authFile(profileDir: Path): Path = configDir(profileDir) / "auth.json"

  private def readAuth(profileDir: Path): IO[Option[ujson.Value]] =
    Files[IO].readUtf8(authFile(profileDir)).compile.string
      .map(text => Try(ujson.read(text)).toOption)
      .handleError(_ => None)

  private def field(json: Option[ujson.Value], name: String): Option[ujson.Value] =
    json.flatMap(_.objOpt).flatMap(_.get(name))

  private def authKey(account: Account, profileDir: Path): IO[Option[String]] =
    buildEnv(account, profileDir).get("COMMAND_CODE_API_KEY").map(_.trim).filter(_.nonEmpty) match {
      case Some(key) => IO.pure(Some(key))
      case None      =>
        readAuth(profileDir).map(json => field(json, "apiKey").flatMap(_.strOpt).map(_.trim).filter(_.nonEmpty))
    }

  private def apiBaseUrl(account: Account, profileDir: Path): String =
    buildEnv(account, profileDir)
      .get("COMMANDCODE_API_URL")
      .map(_.trim.stripSuffix("/"))
      .filter(_.nonEmpty)
      .getOrElse(ApiBaseUrl)

  override def getAuthStatus(account: Account, profileDir: Path): IO[AuthStatusResponse] =
    cliFor(account, profileDir) match {
      case None =>
        authStatusFromFile(account, profileDir, Map("error" -> s"$title CLI ($binaryName) not found in PATH"))
      case Some(cli) =>
        ProcessRunner.run(cli("status", "--json"), timeout = 15.seconds).map { res =>
          val out = res.output
          decode[StatusReply](out).fold(
            authStatus(account, profileDir, Map("rawOutput" -> out.take(500)))
          ) { reply =>
            val loggedIn = reply.authenticated.contains(true)
            authStatus(
              account,
              profileDir,
              Map("rawJson" -> out.take(500)) ++ reply.error.map("error" -> _) ++ reply.model.map("model" -> _),
              loggedIn = loggedIn,
              user = reply.user,
              subscriptionTier = Option.when(loggedIn)("Command Code"),
              authMethod = Option.when(loggedIn)(if (reply.user.isDefined) AuthKind.Account else AuthKind.ApiKey)
            )
          }
        }.handleError(authFailed(account, profileDir)(_))
    }

  private def authStatusFromFile(
      account: Account,
      profileDir: Path,
      details: Map[String, String]
  ): IO[AuthStatusResponse] =
    readAuth(profileDir).map { json =>
      val key      = field(json, "apiKey").flatMap(_.strOpt).filter(_.nonEmpty)
      val user     = field(json, "userName").flatMap(_.strOpt)
      val loggedIn = key.isDefined
      authStatus(
        account,
        profileDir,
        details + ("authFile" -> authFile(profileDir).toString),
        loggedIn = loggedIn,
        user = user,
        subscriptionTier = Option.when(loggedIn)("Command Code"),
        authMethod = Option.when(loggedIn)(AuthKind.ApiKey)
      )
    }.handleError(_ => authStatus(account, profileDir, details))

  override def executeKick(account: Account, profileDir: Path, prompt: String, model: String): IO[KickResult] =
    kick(account, profileDir) { cli =>
      cli.inProfile(
        "-p",
        prompt,
        "-m",
        model,
        "--output-format",
        "json",
        "--skip-onboarding",
        "--no-session"
      )
    } { (res, out) =>
      val last  = jsonLines[KickLine](out).find(_.kind.contains("result"))
      val usage = last.flatMap(_.usage).flatMap { tokens =>
        (tokens.inputTokens, tokens.outputTokens).mapN((input, output) => TokenUsage(input, output, input + output))
      }
      if (res.exitCode == 0 && last.forall(_.subtype.contains("success"))) {
        KickResult(last.flatMap(_.finalText).getOrElse(out).take(300), tokenUsage = usage)
      } else failedKick(res, last.flatMap(_.finalText).getOrElse(out), last.flatMap(_.error))
    }

  override protected def browserLogin(cli: Cli): ProcessRunner.Command = cli.inProfile("login")

  override protected def loginPrompt(output: String): Option[Prompt] = LoginUrl.findFirstIn(output).map(Prompt(_))

  override def signInMethods(auth: AuthState): List[AuthMethod] =
    if (auth.loggedIn) Nil else List(AuthMethod.Interactive, AuthMethod.ApiKey)

  override protected def secretInstructions: String = "Paste your Command Code API key."

  override protected def submitCredentials(
      account: Account,
      profileDir: Path,
      req: AuthSubmitRequest
  ): IO[ApiMessage] =
    req.apiKey.orElse(req.token).map(_.trim).filter(_.nonEmpty) match {
      case None      => IO.pure(ApiMessage("No apiKey or token provided in request body", success = false))
      case Some(key) =>
        readAuth(profileDir).flatMap { existing =>
          val merged = ujson.Obj()
          existing.flatMap(_.objOpt).foreach(_.foreach((name, value) => merged.obj(name) = value))
          merged.obj("apiKey") = ujson.Str(key)
          writeText(authFile(profileDir), ujson.write(merged, indent = 2))
        }.as(
          ApiMessage(
            s"Credentials written for account ${account.id}. Check status via GET /api/accounts/${account.id}/auth/status"
          )
        )
    }

  override protected def signOut(account: Account, profileDir: Path): IO[Unit] =
    cliFor(account, profileDir).traverse_(cli => ProcessRunner.run(cli("logout"), timeout = 10.seconds)) >>
      deleteQuietly(authFile(profileDir))

  private def epochMs(value: ujson.Value): Option[Long] =
    value.numOpt.map(_.toLong).orElse {
      value.strOpt.flatMap { text =>
        text.toLongOption
          .orElse(Try(Instant.parse(text)).toOption.map(_.toEpochMilli))
          .orElse(Try(OffsetDateTime.parse(text)).toOption.map(_.toInstant.toEpochMilli))
      }
    }

  def parseUsage(
      creditsJson: Option[ujson.Value],
      subscription: Option[ujson.Value],
      summary: Option[ujson.Value],
      account: Account,
      nowMs: Long
  ): List[PoolUsage] = {
    val credits = creditsJson.flatMap(json => decode[Credits](ujson.write(json)))
    val model   = kickModel(account)
    def window(limit: Window, poolId: String, name: String, minutes: Long, autoKick: Boolean): Option[PoolUsage] =
      for {
        cap  <- limit.cap
        used <- limit.used
        if cap > 0.0
      } yield PoolUsage(
        poolId = poolId,
        poolName = name,
        windowResetAtEpochMs = limit.resetAt.getOrElse(nowMs + minutes * 60000L),
        remainingFraction = ((cap - used) / cap).max(0.0).min(1.0),
        windowMinutes = minutes,
        autoKickEnabled = autoKick && account.autoKickEnabled,
        model = Some(model)
      )
    val windows = credits.flatMap(_.windowLimits).toList.flatMap { limits =>
      limits.fiveHour
        .flatMap(window(_, FiveHourPool, "Command Code 5-Hour Window", SessionWindowMinutes, autoKick = true))
        .toList ++
        limits.weekly
          .flatMap(window(_, WeeklyPool, "Command Code Weekly Limit", WeeklyWindowMinutes, autoKick = false))
          .toList
    }
    val monthly = for {
      data        <- subscription.flatMap(_.objOpt).flatMap(_.get("data")).flatMap(_.objOpt)
      periodStart <- data.get("currentPeriodStart").flatMap(epochMs)
      periodEnd   <- data.get("currentPeriodEnd").flatMap(epochMs)
      if periodEnd > nowMs
      balance     <- credits.flatMap(_.credits)
      monthlyLeft <- balance.monthlyCredits
      purchased   <- balance.purchasedCredits
      free        <- balance.freeCredits
      spent       <- summary.flatMap(_.objOpt).flatMap(_.get("totalCost")).flatMap(_.numOpt)
      remaining = monthlyLeft + purchased + free
      total     = remaining + spent
      if total > 0.0
    } yield PoolUsage(
      poolId = MonthlyPool,
      poolName = "Command Code Monthly Credits",
      windowResetAtEpochMs = periodEnd,
      remainingFraction = (remaining / total).max(0.0).min(1.0),
      windowMinutes = ((periodEnd - periodStart) / 60000L).max(1L),
      autoKickEnabled = false,
      model = Some(model)
    )
    windows ++ monthly.toList
  }

  private def apiGet(key: String, account: Account, profileDir: Path, path: String): IO[Option[ujson.Value]] =
    ProcessRunner
      .httpGet(apiBaseUrl(account, profileDir) + path, List(s"Authorization: Bearer $key"))
      .map(body => Try(ujson.read(body)).toOption)
      .handleError(_ => None)

  override def discoverUsage(account: Account, profileDir: Path): IO[List[PoolUsage]] = {
    def read: IO[List[PoolUsage]] =
      authKey(account, profileDir).flatMap {
        case None      => IO.pure(Nil)
        case Some(key) =>
          for {
            whoami <- apiGet(key, account, profileDir, "/v1/whoami?limits=1")
            orgId    = field(whoami, "org").flatMap(_.objOpt).flatMap(_.get("id")).flatMap(_.strOpt)
            orgParam = orgId.fold("")(id => s"?orgId=$id")
            credits      <- apiGet(key, account, profileDir, s"/v1/billing/credits$orgParam")
            subscription <- apiGet(key, account, profileDir, s"/v1/billing/subscriptions$orgParam")
            since = subscription
              .flatMap(_.objOpt)
              .flatMap(_.get("data"))
              .flatMap(_.objOpt)
              .flatMap(_.get("currentPeriodStart"))
              .flatMap(epochMs)
            summary <- apiGet(
              key,
              account,
              profileDir,
              s"/v1/usage/summary$orgParam${since.fold("")(value => s"&since=$value")}"
            )
            now <- IO.realTime.map(_.toMillis)
          } yield parseUsage(credits, subscription, summary, account, now)
      }.handleError(_ => Nil)

    importingWhenSignedOut(account, profileDir, getAuthStatus(account, profileDir).map(_.loggedIn))(read)
  }

  override def importHostCredentials(account: Account, profileDir: Path): IO[Unit] =
    importFromHome(
      profileDir,
      ".commandcode/auth.json",
      ".commandcode/config.json",
      ".commandcode/settings.json",
      ".commandcode/providers.json"
    )
}
