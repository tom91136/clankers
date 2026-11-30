package net.kurobako.clankers.backend

import cats.effect.IO
import cats.syntax.all.*
import fs2.io.file.Files
import fs2.io.file.Path
import java.time.Instant
import net.kurobako.clankers.shared.*
import scala.concurrent.duration.*
import scala.util.Try
import upickle.default.*
import upickle.implicits.key

object AgyAgent extends Agent {
  import Agent.*

  override val provider: Provider = Provider.Agy
  override val title: String      = "Antigravity"
  override val binaryName: String = "agy"

  private case class Family(poolId: String, seedName: String, model: String)

  private case class Token(
      @key("id_token_email") email: Option[String] = None,
      @key("auth_method") authMethod: Option[String] = None
  ) derives ReadWriter

  private case class Reply(
      response: Option[String] = None,
      usage: Option[ReportedTokens] = None,
      @key("total_cost_usd") costUSD: Option[Double] = None
  ) extends CliReply derives ReadWriter {
    def text: Option[String] = response.map(_.trim)
  }

  private case class Bucket(
      id: Option[String] = None,
      @key("reset_time") resetTime: Option[String] = None,
      @key("remaining_fraction") remainingFraction: Option[Double] = None,
      window: Option[String] = None
  ) derives ReadWriter

  private case class Group(name: Option[String] = None, buckets: Option[List[Bucket]] = None) derives ReadWriter

  private case class Quota(groups: Option[List[Group]] = None) derives ReadWriter

  private case class SlashCommand(data: Option[Quota] = None) derives ReadWriter

  private case class UsageReply(command: Option[SlashCommand] = None) derives ReadWriter

  private val Gemini = Family("gemini", "Gemini Models", "gemini-3.8-flash-low")
  private val Claude = Family("claude", "Claude and GPT Models", "claude-sonnet-5-5-low")
  private val Argon  = Family("argon", "Gemini 4 Argon", "gemini-4-argon-low")

  override val defaultModel: String = Gemini.model

  private val LoginUrl = """https://accounts\.google\.com/\S+""".r

  override def seedPools(account: Account): List[QuotaPool] = {
    def extra(family: Family, windowMinutes: Long) =
      QuotaPool(family.poolId, family.seedName, family.model, windowMinutes, autoKickEnabled = account.autoKickEnabled)

    List(
      primaryPool(account, Gemini.poolId, Gemini.seedName, SessionWindowMinutes),
      extra(Claude, SessionWindowMinutes),
      extra(Argon, WeeklyWindowMinutes)
    )
  }

  override def configDir(profileDir: Path): Path = profileDir / ".gemini"

  override protected def profileEnv(profileDir: Path): Map[String, String] =
    Map("ANTIGRAVITY_GEMINI_DIR" -> configDir(profileDir).toString)

  private def cliDir(profileDir: Path): Path = configDir(profileDir) / "antigravity-cli"

  private def apiKeyFile(profileDir: Path): Path = cliDir(profileDir) / "api_key.txt"

  private def tokenFile(profileDir: Path): Path = cliDir(profileDir) / "antigravity-oauth-token"

  override def getAuthStatus(account: Account, profileDir: Path): IO[AuthStatusResponse] =
    checkAuth(account, profileDir) { cli =>
      ProcessRunner.run(cli("models"), timeout = 10.seconds).map { res =>
        val out      = res.output
        val loggedIn = res.exitCode == 0 && (out.contains("gemini-") || out.contains("claude-"))
        val state    = if (loggedIn) "Connected" else "Not authenticated"
        authStatus(account, profileDir, Map("status" -> state, "outputSnippet" -> out.take(200)), loggedIn = loggedIn)
      }.flatMap(withTokenIdentity(_, profileDir))
    }

  private def withTokenIdentity(status: AuthStatusResponse, profileDir: Path): IO[AuthStatusResponse] =
    if (!status.loggedIn) IO.pure(status)
    else
      Files[IO].readUtf8(tokenFile(profileDir)).compile.string.map { content =>
        decode[Token](content).fold(status) { token =>
          val kind = token.authMethod.collect { case "consumer" => AuthKind.Account }
          status.copy(user = token.email, authMethod = kind)
        }
      }.handleError(_ => status)

  override def executeKick(account: Account, profileDir: Path, prompt: String, model: String): IO[KickResult] =
    kick(account, profileDir) { cli =>
      cli.inProfile("-p", prompt, "--model", model, "--effort", "low", "--output-format", "json")
    } { (res, out) =>
      if (res.exitCode == 0) jsonReply[Reply](out)
      else failedKick(res, out)
    }

  // agy takes the pasted code only from a terminal, which script provides
  override protected def browserLogin(cli: Cli): ProcessRunner.Command = {
    val usage = s"'${cli.bin}' -p /usage --output-format json"
    cli.inProfile().copy(program = "script", args = List("-qefc", usage, "/dev/null")).withEnv("TERM", "dumb")
  }

  override protected def loginPrompt(output: String): Option[Prompt] = LoginUrl.findFirstIn(output).map(Prompt(_))

  override protected def loginLifetime: FiniteDuration = 2.minutes

  override protected def codeInstructions: String = "Sign in and paste the code shown within 60 seconds."

  override protected def submitCredentials(
      account: Account,
      profileDir: Path,
      req: AuthSubmitRequest
  ): IO[ApiMessage] =
    req.apiKey match {
      case Some(key) =>
        writeText(apiKeyFile(profileDir), key).as(
          ApiMessage(s"Updated auth config for Antigravity account ${account.id}")
        )
      case None => IO.pure(ApiMessage("No apiKey provided in request body", success = false))
    }

  override protected def signOut(account: Account, profileDir: Path): IO[Unit] =
    List(apiKeyFile(profileDir), tokenFile(profileDir)).traverse_(deleteQuietly(_))

  private def parseUsage(reply: UsageReply, nowMs: Long): List[PoolUsage] =
    for {
      group <- reply.command.flatMap(_.data).flatMap(_.groups).toList.flatten
      name = group.name.getOrElse("")
      bucket    <- group.buckets.toList.flatten
      id        <- bucket.id.toList
      resetTime <- bucket.resetTime.toList
      remaining <- bucket.remainingFraction.toList
    } yield {
      val weekly  = bucket.window.exists(_.equalsIgnoreCase("weekly")) || id.contains("weekly")
      val minutes = if (weekly) WeeklyWindowMinutes else SessionWindowMinutes
      val argon   = name.toLowerCase.contains(Argon.poolId) || id.contains(Argon.poolId)
      val family  =
        if (argon) Argon else if (name.toLowerCase.contains(Gemini.poolId)) Gemini else Claude
      PoolUsage(
        poolId = if (weekly && !argon) s"${family.poolId}-weekly" else family.poolId,
        poolName = s"${name.replaceAll("(?i) models$", "")} ${windowLabel(minutes)} limit",
        windowResetAtEpochMs =
          Try(Instant.parse(resetTime).toEpochMilli).getOrElse(nowMs + SessionWindowMinutes * 60000L),
        remainingFraction = remaining,
        windowMinutes = minutes,
        autoKickEnabled = argon || !weekly,
        model = Some(family.model)
      )
    }

  override def discoverUsage(account: Account, profileDir: Path): IO[List[PoolUsage]] =
    cliFor(account, profileDir) match {
      case None      => IO.pure(Nil)
      case Some(cli) =>
        val command = cli.inProfile("-p", "/usage", "--output-format", "json")
        IO.realTime.map(_.toMillis).flatMap { now =>
          ProcessRunner.run(command, timeout = 15.seconds).map { res =>
            val out = res.output
            if (res.exitCode == 0) decode[UsageReply](out).toList.flatMap(parseUsage(_, now)) else Nil
          }
        }.handleError(_ => Nil)
    }

  override def importHostCredentials(account: Account, profileDir: Path): IO[Unit] =
    importFromHome(profileDir, ".gemini/antigravity-cli/settings.json", ".gemini/config/config.json")
}
