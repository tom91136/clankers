package net.kurobako.clankers.backend

import cats.effect.IO
import cats.syntax.all.*
import fs2.io.file.Files
import fs2.io.file.Path
import java.time.Instant
import java.time.LocalDate
import java.time.LocalDateTime
import java.time.OffsetDateTime
import java.time.YearMonth
import java.time.ZoneId
import java.time.ZoneOffset
import java.time.temporal.ChronoUnit
import net.kurobako.clankers.shared.*
import scala.concurrent.duration.*
import scala.util.Try
import scala.util.matching.Regex
import scribe.cats.io
import upickle.default.*
import upickle.implicits.key

object ClaudeAgent extends Agent {
  import Agent.*

  private case class OAuth(
      accessToken: Option[String] = None,
      expiresAt: Option[Long] = None,
      rateLimitTier: Option[String] = None
  ) derives ReadWriter

  private case class Credentials(claudeAiOauth: Option[OAuth] = None) derives ReadWriter

  private case class SessionToken(claudeAiSessionKey: String, accessToken: String) derives ReadWriter

  private case class ApiKeySettings(anthropicApiKey: String) derives ReadWriter

  private case class AuthReport(
      loggedIn: Option[Boolean] = None,
      email: Option[String] = None,
      subscriptionType: Option[String] = None,
      authMethod: Option[String] = None,
      configDirectory: Option[String] = None
  ) derives ReadWriter

  private case class Reply(
      result: Option[String] = None,
      usage: Option[ReportedTokens] = None,
      @key("total_cost_usd") costUSD: Option[Double] = None
  ) extends CliReply derives ReadWriter {
    def text: Option[String] = result
  }

  private case class Window(utilization: Option[Double] = None, @key("resets_at") resetsAt: Option[String] = None)
      derives ReadWriter

  private case class Named(@key("display_name") displayName: Option[String] = None) derives ReadWriter

  private case class Scope(model: Option[Named] = None, surface: Option[Named] = None) derives ReadWriter

  private case class ScopedLimit(
      kind: Option[String] = None,
      percent: Option[Double] = None,
      @key("resets_at") resetsAt: Option[String] = None,
      scope: Option[Scope] = None
  ) derives ReadWriter

  private case class OAuthUsage(
      @key("five_hour") fiveHour: Option[Window] = None,
      @key("seven_day") sevenDay: Option[Window] = None,
      limits: Option[List[ScopedLimit]] = None
  ) derives ReadWriter

  private case class ApiCredits(adminKey: String, monthlyUSD: Double, renewsOn: String) derives ReadWriter

  private case class Cost(amount: String) derives ReadWriter

  private case class CostRow(cost: Cost) derives ReadWriter

  private case class CostReport(data: List[CostRow]) derives ReadWriter

  case class CreditPeriod(start: Instant, end: Instant)

  override val provider: Provider   = Provider.Claude
  override val title: String        = "Claude"
  override val binaryName: String   = "claude"
  override val defaultModel: String = "haiku"

  private val SessionPool     = "default"
  private val WeeklyPool      = "claude-weekly"
  private val CreditsPool     = "api-credits"
  private val OAuthUsageUrl   = "https://api.anthropic.com/api/oauth/usage"
  private val OAuthBetaHeader = "anthropic-beta: oauth-2025-04-20"
  private val CostUrl         = "https://api.anthropic.com/v1/organizations/analytics/cost"
  private val CostHeaders     = List("anthropic-version: 2026-10-21", "anthropic-beta: analytics-usage-cost-2026-08-24")

  private val AuthFailureMarkers = List(
    "oauth",
    "authenticate",
    "authentication",
    "unauthorized",
    "invalid token",
    "token expired",
    "expired token",
    "invalid api key",
    "not logged in"
  )

  private val TierMultiplier: Regex = """_(\d+x)$""".r

  private val Months: Map[String, Int] =
    List("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")
      .zip(1 to 12)
      .toMap

  private val SessionLine: Regex =
    """(?i)Current session(?:\s*\(([^)]+)\))?:\s*(\d+)%\s*(?:used)?(?:.*?\bresets\s+([A-Za-z]{3})\s+(\d+),\s*(\d+)(?::(\d+))?\s*(am|pm)\s*\(([^)]+)\))?""".r

  private val WeekLine: Regex =
    """(?i)Current week(?:\s*\(([^)]+)\))?:\s*(\d+)%\s*(?:used)?.*?\bresets\s+([A-Za-z]{3})\s+(\d+),\s*(\d+)(?::(\d+))?\s*(am|pm)\s*\(([^)]+)\)""".r

  override def seedPools(account: Account): List[QuotaPool] = {
    def weekly(id: String, name: String) =
      QuotaPool(id, name, kickModel(account), WeeklyWindowMinutes, autoKickEnabled = false)

    List(
      primaryPool(account, SessionPool, "Claude Subscription (5-Hour Window)", SessionWindowMinutes),
      weekly(WeeklyPool, "Claude Weekly Limit (All Models)"),
      weekly(s"$WeeklyPool-fable", "Claude Weekly Limit (Fable)")
    )
  }

  override def configDir(profileDir: Path): Path = profileDir / ".claude"

  override protected def profileEnv(profileDir: Path): Map[String, String] =
    Map("CLAUDE_CONFIG_DIR" -> configDir(profileDir).toString)

  private def credentialsFile(profileDir: Path): Path = configDir(profileDir) / ".credentials.json"

  private def oauthCredentials(profileDir: Path): IO[Option[OAuth]] =
    Files[IO].readUtf8(credentialsFile(profileDir)).compile.string
      .map(decode[Credentials](_).flatMap(_.claudeAiOauth))
      .handleError(_ => None)

  private def retryAfterImport[A](account: Account, profileDir: Path)(run: => IO[A])(needsImport: A => Boolean): IO[A] =
    run.flatMap(r => if (needsImport(r)) importHostCredentials(account, profileDir) >> run else IO.pure(r))

  private def isAuthFailure(res: KickResult): Boolean =
    res.error.exists { err =>
      val lower = err.toLowerCase
      AuthFailureMarkers.exists(lower.contains(_))
    }

  override def getAuthStatus(account: Account, profileDir: Path): IO[AuthStatusResponse] =
    checkAuth(account, profileDir) { cli =>
      retryAfterImport(account, profileDir)(readAuthStatus(cli))(!_.loggedIn)
        .flatMap(withPlanLabel(_, profileDir))
    }

  private def withPlanLabel(status: AuthStatusResponse, profileDir: Path): IO[AuthStatusResponse] =
    oauthCredentials(profileDir).map { oauth =>
      val tier       = oauth.flatMap(_.rateLimitTier)
      val multiplier = tier.flatMap(TierMultiplier.findFirstMatchIn(_)).map(_.group(1))
      status.copy(subscriptionTier =
        status.subscriptionTier.map(plan => (plan.capitalize :: multiplier.toList).mkString(" "))
      )
    }

  private def readAuthStatus(cli: Cli): IO[AuthStatusResponse] =
    ProcessRunner.run(cli("auth", "status", "--json"), timeout = 10.seconds).map { res =>
      val out = res.stdout.trim
      decode[AuthReport](out).fold(
        authStatus(
          cli.account,
          cli.profileDir,
          Map("rawOutput" -> out, "stderr" -> res.stderr),
          loggedIn = out.contains("\"loggedIn\":true") || out.contains("\"loggedIn\": true")
        )
      ) { report =>
        val status = authStatus(
          cli.account,
          cli.profileDir,
          Map("rawJson" -> out),
          loggedIn = report.loggedIn.contains(true),
          user = report.email,
          subscriptionTier = report.subscriptionType,
          authMethod = report.authMethod.collect {
            case "claude.ai" | "oauth_token"  => AuthKind.Account
            case "api_key" | "api_key_helper" => AuthKind.ApiKey
          }
        )
        report.configDirectory.fold(status)(dir => status.copy(configDir = dir))
      }
    }.handleError(authFailed(cli.account, cli.profileDir)(_))

  override def executeKick(account: Account, profileDir: Path, prompt: String, model: String): IO[KickResult] = {
    def once = kick(account, profileDir) { cli =>
      cli.inProfile(
        "-p",
        prompt,
        "--model",
        model,
        "--effort",
        "low",
        "--tools",
        "",
        "--no-session-persistence",
        "--output-format",
        "json"
      ).withEnv("CLAUDE_CODE_DISABLE_THINKING", "1")
    } { (res, out) =>
      if (res.exitCode == 0) jsonReply[Reply](out)
      else {
        val reply = decode[Reply](out).flatMap(_.result)
        failedKick(res, reply.getOrElse(out), reply)
      }
    }

    retryAfterImport(account, profileDir)(once)(isAuthFailure(_))
  }

  override protected def browserLogin(cli: Cli): Option[ProcessRunner.Command] = Some(cli("auth", "login"))

  override protected def loginPrompt(output: String): Option[Prompt] =
    output.split("\\s+").find(_.startsWith("https://")).map(Prompt(_))

  override protected def submitCredentials(
      account: Account,
      profileDir: Path,
      req: AuthSubmitRequest
  ): IO[ApiMessage] = {
    val writeKey = req.apiKey.traverse_ { key =>
      writeText(configDir(profileDir) / "settings.json", write(ApiKeySettings(key)))
    }
    val writeToken = req.token.traverse_ { token =>
      writeText(credentialsFile(profileDir), write(SessionToken(token, token)))
    }
    (writeKey >> writeToken).as(
      ApiMessage(
        s"Credentials written for account ${account.id}. Check status via GET /api/accounts/${account.id}/auth/status"
      )
    )
  }

  override protected def signOut(account: Account, profileDir: Path): IO[Unit] = {
    val command = cliFor(account, profileDir).traverse_ { cli =>
      ProcessRunner.run(cli("auth", "logout"), timeout = 5.seconds)
    }
    deleteQuietly(credentialsFile(profileDir)) >> command
  }

  private def slug(name: String): String =
    name.toLowerCase.replaceAll("[^a-z0-9]+", "-").stripPrefix("-").stripSuffix("-")

  private def limit(
      account: Account,
      poolId: String,
      group: String,
      usedPercent: Double,
      resetMs: Long,
      windowMinutes: Long
  ): PoolUsage =
    PoolUsage(
      poolId = poolId,
      poolName = s"$group ${windowLabel(windowMinutes)} limit",
      windowResetAtEpochMs = resetMs,
      remainingFraction = remainingOf(usedPercent),
      windowMinutes = windowMinutes,
      autoKickEnabled = windowMinutes == SessionWindowMinutes,
      model = Some(kickModel(account))
    )

  private def sessionUsage(group: Option[String], usedPercent: Double, resetMs: Long, account: Account): PoolUsage = {
    val named  = group.filter(_.nonEmpty)
    val poolId = named.fold(SessionPool)(g => s"session-${slug(g)}")
    limit(account, poolId, named.getOrElse("Claude"), usedPercent, resetMs, SessionWindowMinutes)
  }

  private def weeklyUsage(group: String, usedPercent: Double, resetMs: Long, account: Account): PoolUsage = {
    val name            = slug(group)
    val all             = name == "all-models" || name == "all"
    val (poolId, shown) = if (all) (WeeklyPool, "All models") else (s"$WeeklyPool-$name", group)
    limit(account, poolId, shown, usedPercent, resetMs, WeeklyWindowMinutes)
  }

  private def freshSessionReset(nowMs: Long): Long = nowMs + SessionWindowMinutes * 60000L

  def parseOAuthUsage(body: String, account: Account, nowMs: Long): List[PoolUsage] = {
    def resetOf(text: Option[String]): Option[Long] =
      text.flatMap(s => Try(OffsetDateTime.parse(s).toInstant.toEpochMilli).toOption)

    decode[OAuthUsage](body).toList.flatMap { usage =>
      val session = for {
        window <- usage.fiveHour
        used   <- window.utilization
        reset  <- resetOf(window.resetsAt).orElse(Option.when(used == 0.0)(freshSessionReset(nowMs)))
      } yield sessionUsage(None, used, reset, account)
      val weekly = for {
        window <- usage.sevenDay
        used   <- window.utilization
        reset  <- resetOf(window.resetsAt)
      } yield weeklyUsage("all models", used, reset, account)
      val scoped = for {
        entry <- usage.limits.toList.flatten
        if entry.kind.contains("weekly_scoped")
        scope <- entry.scope.toList
        name  <- List(scope.model, scope.surface).flatten.flatMap(_.displayName).take(1)
        used  <- entry.percent.toList
        reset <- resetOf(entry.resetsAt).toList
      } yield weeklyUsage(name, used, reset, account)
      session.toList ++ weekly ++ scoped
    }
  }

  private def oauthToken(profileDir: Path, nowMs: Long): IO[Option[String]] =
    oauthCredentials(profileDir).map { oauth =>
      oauth.filter(_.expiresAt.exists(_ > nowMs)).flatMap(_.accessToken)
    }

  private def discoverFromApi(account: Account, profileDir: Path): IO[List[PoolUsage]] =
    IO.realTime.map(_.toMillis).flatMap { now =>
      oauthToken(profileDir, now).flatMap {
        case None        => IO.pure(Nil)
        case Some(token) =>
          ProcessRunner.httpGet(OAuthUsageUrl, List(s"Authorization: Bearer $token", OAuthBetaHeader))
            .map(parseOAuthUsage(_, account, now))
      }
    }.handleError(_ => Nil)

  private def resetTime(line: Regex.Match, nowMs: Long): Option[Long] =
    for {
      day       <- line.group(4).toIntOption
      clockHour <- line.group(5).toIntOption
      minute    <- Option(line.group(6)).fold(Option(0))(_.toIntOption)
      reset     <- Try {
        val zone  = ZoneId.of(line.group(8))
        val now   = Instant.ofEpochMilli(nowMs).atZone(zone)
        val month = Months.getOrElse(line.group(3).capitalize, 1)
        val year  = if (month < now.getMonthValue) now.getYear + 1 else now.getYear
        val half  = line.group(7)
        val hour  =
          if (half.equalsIgnoreCase("pm") && clockHour < 12) clockHour + 12
          else if (half.equalsIgnoreCase("am") && clockHour == 12) 0
          else clockHour
        LocalDateTime.of(year, month, day, hour, minute).atZone(zone).toInstant.toEpochMilli
      }.toOption
    } yield reset

  def parseUsageOutput(text: String, account: Account, nowMs: Long): List[PoolUsage] =
    text.linesIterator.map(_.trim).flatMap { line =>
      SessionLine.findFirstMatchIn(line) match {
        case Some(m) =>
          val used  = m.group(2).toDouble
          val reset =
            if (Option(m.group(3)).isDefined) resetTime(m, nowMs)
            else Option.when(used == 0.0)(freshSessionReset(nowMs))
          reset.map(sessionUsage(Option(m.group(1)).map(_.trim), used, _, account))
        case None =>
          WeekLine.findFirstMatchIn(line).flatMap { m =>
            val group = Option(m.group(1)).fold("all models")(_.trim)
            resetTime(m, nowMs).map(weeklyUsage(group, m.group(2).toDouble, _, account))
          }
      }
    }.toList

  def creditPeriod(renewsOn: LocalDate, nowMs: Long): CreditPeriod = {
    val today                     = Instant.ofEpochMilli(nowMs).atZone(ZoneOffset.UTC).toLocalDate
    val months                    = ChronoUnit.MONTHS.between(YearMonth.from(renewsOn), YearMonth.from(today))
    val completed                 = if (renewsOn.plusMonths(months).isAfter(today)) months - 1 else months
    def renewal(n: Long): Instant = renewsOn.plusMonths(n).atStartOfDay(ZoneOffset.UTC).toInstant
    CreditPeriod(renewal(completed), renewal(completed + 1))
  }

  def parseCreditUsage(body: String, monthlyUSD: Double, period: CreditPeriod, account: Account): Option[PoolUsage] =
    for {
      report <- decode[CostReport](body)
      cents  <- report.data.traverse(_.cost.amount.toDoubleOption)
      if monthlyUSD > 0.0
    } yield limit(
      account,
      CreditsPool,
      "API credits",
      cents.sum / monthlyUSD,
      period.end.toEpochMilli,
      ChronoUnit.MINUTES.between(period.start, period.end)
    )

  private def readCredits(account: Account, file: Path): IO[PoolUsage] =
    for {
      text    <- Files[IO].readUtf8(file).compile.string
      credits <- IO.fromOption(decode[ApiCredits](text))(
        IllegalArgumentException(s"$file needs adminKey, monthlyUSD, and renewsOn")
      )
      renewsOn <- IO(LocalDate.parse(credits.renewsOn))
      now      <- IO.realTime.map(_.toMillis)
      period = creditPeriod(renewsOn, now)
      body <- ProcessRunner.httpGet(
        s"$CostUrl?starting_at=${period.start}",
        s"x-api-key: ${credits.adminKey}" :: CostHeaders
      )
      usage <- IO.fromOption(parseCreditUsage(body, credits.monthlyUSD, period, account))(
        IllegalStateException("no usable cost report returned")
      )
    } yield usage

  private def discoverCredits(account: Account, profileDir: Path): IO[List[PoolUsage]] = {
    val file = profileDir / "api-credits.json"
    Files[IO].exists(file).ifM(readCredits(account, file).map(List(_)), IO.pure(Nil))
      .handleErrorWith(e => io.warn(s"Could not read API credits of '${account.id}': ${e.getMessage}").as(Nil))
  }

  private def discoverPlan(account: Account, profileDir: Path): IO[List[PoolUsage]] =
    discoverFromApi(account, profileDir).flatMap {
      case Nil   => discoverFromCli(account, profileDir)
      case pools => IO.pure(pools)
    }.map { pools =>
      if (pools.exists(_.autoKickEnabled)) pools
      else pools.map(p => p.copy(autoKickEnabled = p.poolId == WeeklyPool))
    }

  override def discoverUsage(account: Account, profileDir: Path): IO[List[PoolUsage]] =
    discoverPlan(account, profileDir).flatMap {
      case Nil   => IO.pure(Nil)
      case pools => discoverCredits(account, profileDir).map(pools ++ _)
    }

  private def discoverFromCli(account: Account, profileDir: Path): IO[List[PoolUsage]] =
    cliFor(account, profileDir) match {
      case None      => IO.pure(Nil)
      case Some(cli) =>
        val command = cli.inProfile("-p", "/usage", "--output-format", "json", "--no-session-persistence")
        val read    = IO.realTime.map(_.toMillis).flatMap { now =>
          ProcessRunner.run(command, timeout = 15.seconds).map { res =>
            val out = res.output
            if (res.exitCode == 0 && out.nonEmpty) {
              decode[Reply](out).toList.flatMap(r => parseUsageOutput(r.result.getOrElse(out), account, now))
            } else Nil
          }
        }.handleError(_ => Nil)
        val loggedIn = readAuthStatus(cli).map(_.loggedIn)
        importingWhenSignedOut(account, profileDir, loggedIn)(read)
    }

  override def importHostCredentials(account: Account, profileDir: Path): IO[Unit] =
    importFromHome(profileDir, ".claude/.credentials.json", ".claude/settings.json", ".claude.json") >>
      copyIfExists(hostHome / ".claude.json", configDir(profileDir) / ".claude.json")
}
