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

  private case class Family(poolId: String, seedName: String)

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

  private val Gemini = Family("gemini", "Gemini Models")
  private val Claude = Family("claude", "Claude and GPT Models")

  override val defaultModel: String = ""

  private val LoginUrl = """https://accounts\.google\.com/\S+""".r

  override def seedPools(account: Account): List[QuotaPool] =
    List(Gemini, Claude).map(f => primaryPool(account, f.poolId, f.seedName, SessionWindowMinutes))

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
      val choice = if (model.isEmpty) Nil else List("--model", model)
      cli.inProfile(List("-p", prompt) ++ choice ++ List("--output-format", "json")*)
    } { (res, out) =>
      if (res.exitCode == 0) jsonReply[Reply](out)
      else failedKick(res, out)
    }

  // agy takes the pasted code only from a terminal, which script provides
  override protected def browserLogin(cli: Cli): Option[ProcessRunner.Command] = {
    val usage = s"'${cli.bin}' -p /usage --output-format json"
    Some(cli.inProfile().copy(program = "script", args = List("-qefc", usage, "/dev/null")).withEnv("TERM", "dumb"))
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

  // agy lists each family from its largest model to its smallest
  private def smallestModel(listing: String, family: Family): Option[String] =
    listing.linesIterator
      .map(_.takeWhile(!_.isWhitespace))
      .filter(id => id.startsWith(s"${family.poolId}-") && id.endsWith("-low"))
      .toList
      .lastOption

  private def parseUsage(reply: UsageReply, models: String, nowMs: Long): List[PoolUsage] =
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
      val family  = if (name.toLowerCase.contains(Gemini.poolId)) Gemini else Claude
      PoolUsage(
        poolId = if (weekly) s"${family.poolId}-weekly" else family.poolId,
        poolName = s"${name.replaceAll("(?i) models$", "").replace(" and ", "/")} ${windowLabel(minutes)}",
        windowResetAtEpochMs =
          Try(Instant.parse(resetTime).toEpochMilli).getOrElse(nowMs + SessionWindowMinutes * 60000L),
        remainingFraction = remaining,
        windowMinutes = minutes,
        autoKickEnabled = !weekly,
        model = smallestModel(models, family)
      )
    }

  override def discoverUsage(account: Account, profileDir: Path): IO[List[PoolUsage]] =
    cliFor(account, profileDir) match {
      case None      => IO.pure(Nil)
      case Some(cli) =>
        val usage  = cli.inProfile("-p", "/usage", "--output-format", "json")
        val models = cli.inProfile("models")
        (
          IO.realTime.map(_.toMillis),
          ProcessRunner.run(usage, timeout = 15.seconds),
          ProcessRunner.run(models, timeout = 10.seconds)
        ).mapN { (now, res, listed) =>
          val listing = if (listed.exitCode == 0) listed.output else ""
          if (res.exitCode == 0) decode[UsageReply](res.output).toList.flatMap(parseUsage(_, listing, now)) else Nil
        }.handleError(_ => Nil)
    }

  override def importHostCredentials(account: Account, profileDir: Path): IO[Unit] =
    importFromHome(profileDir, ".gemini/antigravity-cli/settings.json", ".gemini/config/config.json")
}
