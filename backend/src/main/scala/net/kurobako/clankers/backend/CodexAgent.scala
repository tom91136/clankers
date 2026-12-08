package net.kurobako.clankers.backend

import cats.effect.IO
import cats.syntax.all.*
import fs2.io.file.Path
import net.kurobako.clankers.shared.*
import scala.concurrent.duration.*
import upickle.default.*
import upickle.implicits.key

object CodexAgent extends CodexAgent {

  private case class ClientInfo(name: String, title: Option[String], version: String) derives ReadWriter

  private case class Params(clientInfo: Option[ClientInfo] = None, refreshToken: Option[Boolean] = None)
      derives ReadWriter

  private case class Request(method: String, id: Option[Int] = None, params: Option[Params] = None) derives ReadWriter

  private case class Envelope(id: Option[Int] = None) derives ReadWriter

  private case class Profile(
      email: Option[String] = None,
      planType: Option[String] = None,
      @key("type") kind: Option[String] = None
  ) derives ReadWriter

  private case class RateWindow(
      windowDurationMins: Option[Long] = None,
      usedPercent: Option[Double] = None,
      resetsAt: Option[Long] = None
  ) derives ReadWriter

  private case class RateLimit(
      limitId: Option[String] = None,
      limitName: Option[String] = None,
      primary: Option[RateWindow] = None,
      secondary: Option[RateWindow] = None
  ) derives ReadWriter

  private case class Reading(
      account: Option[Profile] = None,
      rateLimitsByLimitId: Option[Map[String, RateLimit]] = None
  ) derives ReadWriter

  private case class Reply(result: Option[Reading] = None) derives ReadWriter

  private case class Item(text: Option[String] = None) derives ReadWriter

  private case class Event(
      @key("type") kind: Option[String] = None,
      item: Option[Item] = None,
      usage: Option[Agent.ReportedTokens] = None
  ) derives ReadWriter
}

class CodexAgent extends Agent {
  import Agent.*
  import CodexAgent.*

  override val provider: Provider   = Provider.Codex
  override val title: String        = "Codex"
  override val binaryName: String   = "codex"
  override val defaultModel: String = "gpt-reserve"

  private val MainPool          = "default"
  private val DeviceUrl         = "https://auth.openai.com/codex/device"
  private val DeviceCodePattern = """(?m)^\s*([A-Z0-9]{4,6}-[A-Z0-9]{4,6})\s*$""".r
  private val PrimarySlot       = "primary"
  private val SeedWindowMinutes = 240L

  override def seedPools(account: Account): List[QuotaPool] =
    List(primaryPool(account, MainPool, "Codex Subscription", SeedWindowMinutes))

  override def configDir(profileDir: Path): Path = profileDir / ".codex"

  override protected def profileEnv(profileDir: Path): Map[String, String] =
    Map("CODEX_HOME" -> configDir(profileDir).toString)

  override def getAuthStatus(account: Account, profileDir: Path): IO[AuthStatusResponse] =
    checkAuth(account, profileDir) { cli =>
      ProcessRunner.run(cli("login", "status"), timeout = 10.seconds).flatMap { res =>
        val out      = res.output
        val loggedIn = out.contains("Logged in") && !out.contains("Not logged in")
        (if (loggedIn) readAccount(cli) else IO.pure(None)).map { signedIn =>
          authStatus(
            account,
            profileDir,
            Map("rawOutput" -> out),
            loggedIn = loggedIn,
            user = signedIn.flatMap(_.email),
            subscriptionTier = signedIn.flatMap(_.planType).map(_.capitalize),
            authMethod = signedIn.flatMap(_.kind).collect {
              case "chatgpt" => AuthKind.Account
              case "apiKey"  => AuthKind.ApiKey
            }
          )
        }
      }
    }

  override def executeKick(account: Account, profileDir: Path, prompt: String, model: String): IO[KickResult] =
    kick(account, profileDir) { cli =>
      cli.inProfile(
        "exec",
        "-m",
        model,
        "-c",
        "model_reasoning_effort=\"low\"",
        "--ephemeral",
        "--skip-git-repo-check",
        "--json",
        prompt
      )
    } { (res, out) =>
      if (res.exitCode == 0) readReply(out) else failedKick(res, out)
    }

  private def readReply(out: String): KickResult = {
    val events                                   = jsonLines[Event](out)
    def of(kind: String): List[CodexAgent.Event] = events.filter(_.kind.contains(kind))
    val text                                     = of("item.completed").flatMap(_.item).flatMap(_.text).lastOption
    val usage                                    = of("turn.completed").flatMap(_.usage).flatMap { tokens =>
      (tokens.input, tokens.output).mapN((input, output) => TokenUsage(input, output, input + output))
    }.lastOption
    KickResult(text.getOrElse(out).take(300), tokenUsage = usage)
  }

  override protected def browserLogin(cli: Cli): Option[ProcessRunner.Command] =
    Some(cli.inProfile("login", "--device-auth"))

  override protected def loginPrompt(output: String): Option[Prompt] =
    DeviceCodePattern.findFirstMatchIn(output).map(found => Prompt(DeviceUrl, Some(found.group(1))))

  override protected def loginLifetime: FiniteDuration = 15.minutes

  override def signInMethods(auth: AuthState): List[AuthMethod] =
    if (auth.loggedIn) Nil else List(AuthMethod.DeviceCode, AuthMethod.ApiKey)

  override protected def submitCredentials(
      account: Account,
      profileDir: Path,
      req: AuthSubmitRequest
  ): IO[ApiMessage] =
    cliFor(account, profileDir) match {
      case None      => IO.pure(ApiMessage("Codex binary not found", success = false))
      case Some(cli) =>
        def login(flag: String, secret: String, kind: String): IO[ApiMessage] =
          ProcessRunner.run(cli("login", flag), stdin = secret).map { res =>
            ApiMessage(s"$kind submission result: ${res.output.take(200)}", success = res.exitCode == 0)
          }
        req.token.map(login("--with-access-token", _, "Token"))
          .orElse(req.apiKey.map(login("--with-api-key", _, "API key")))
          .getOrElse(IO.pure(ApiMessage("No token or apiKey provided in request body", success = false)))
    }

  override protected def signOut(account: Account, profileDir: Path): IO[Unit] =
    cliFor(account, profileDir).traverse_(cli => ProcessRunner.run(cli("logout"), timeout = 5.seconds))

  private def appServerRequest(call: Request): String = List(
    Request("initialize", Some(0), Some(Params(clientInfo = Some(ClientInfo("clankers", None, "0"))))),
    Request("initialized"),
    call.copy(id = Some(1))
  ).map(write(_) + "\n").mkString

  private def askAppServer(cli: Cli, call: Request, timeout: FiniteDuration): IO[Option[String]] =
    ProcessRunner.awaitLine(cli.inProfile("app-server"), appServerRequest(call), timeout)(isReply(_))

  private def readAccount(cli: Cli): IO[Option[Profile]] = {
    val call = Request("account/read", params = Some(Params(refreshToken = Some(false))))
    askAppServer(cli, call, 15.seconds).map(_.flatMap(decode[Reply](_)).flatMap(_.result).flatMap(_.account))
  }

  private def isReply(line: String): Boolean = decode[Envelope](line).exists(_.id.contains(1))

  def parseRateLimits(reply: String, account: Account, nowMs: Long): List[PoolUsage] =
    for {
      reading        <- decode[Reply](reply).flatMap(_.result).toList
      limit          <- reading.rateLimitsByLimitId.toList.flatMap(_.values).sortBy(_.limitId)
      limitId        <- limit.limitId.toList
      (slot, window) <- List(PrimarySlot -> limit.primary, "secondary" -> limit.secondary)
        .flatMap((slot, window) => window.map(slot -> _))
      minutes <- window.windowDurationMins.toList
      used    <- window.usedPercent.toList
    } yield {
      val main = limitId == "codex"
      val name = if (main) "Codex" else limit.limitName.getOrElse(limitId)
      PoolUsage(
        poolId = if (main && slot == PrimarySlot) MainPool else s"$limitId-$slot",
        poolName = s"$name ${windowLabel(minutes)} limit",
        windowResetAtEpochMs = window.resetsAt.fold(nowMs + minutes * 60000L)(_ * 1000L),
        remainingFraction = remainingOf(used),
        windowMinutes = minutes,
        autoKickEnabled = main && slot == PrimarySlot,
        model = Some(kickModel(account))
      )
    }

  override def discoverUsage(account: Account, profileDir: Path): IO[List[PoolUsage]] =
    cliFor(account, profileDir) match {
      case None      => IO.pure(Nil)
      case Some(cli) =>
        val read = askAppServer(cli, Request("account/rateLimits/read"), 30.seconds).flatMap { reply =>
          IO.realTime.map(now => reply.toList.flatMap(parseRateLimits(_, account, now.toMillis)))
        }.handleError(_ => Nil)
        importingWhenSignedOut(account, profileDir, getAuthStatus(account, profileDir).map(_.loggedIn))(read)
    }

  override def importHostCredentials(account: Account, profileDir: Path): IO[Unit] =
    importFromHome(profileDir, ".codex/auth.json", ".codex/config.toml")
}
