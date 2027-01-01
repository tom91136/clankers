package net.kurobako.clankers.backend

import cats.effect.IO
import cats.effect.SyncIO
import cats.effect.std.Mutex
import cats.syntax.all.*
import fs2.io.file.CopyFlag
import fs2.io.file.CopyFlags
import fs2.io.file.Files
import fs2.io.file.Path
import java.net.URI
import java.time.DayOfWeek
import java.time.Instant
import java.time.LocalDateTime
import java.time.ZoneOffset
import java.time.temporal.ChronoUnit
import net.kurobako.clankers.shared.*
import scala.concurrent.duration.*
import scala.util.Try
import scribe.cats.io
import upickle.default.*
import upickle.implicits.key

object TarkaAgent extends TarkaAgent {

  case class Rates(input: Double, cachedInput: Double, output: Double) {
    def cost(uncachedTokens: Double, cachedTokens: Double, outputTokens: Double): Double =
      (uncachedTokens * input + cachedTokens * cachedInput + outputTokens * output) / 1e6
  }

  // the price list counts in millionths of a cent
  case class ListPrice(input: Long, cached: Long, output: Long) derives ReadWriter {
    def rates: Rates = Rates(input / 1e8, cached / 1e8, output / 1e8)
  }

  case class Current(currency: String, @key("monthly_minor") monthlyMinor: Long) derives ReadWriter

  case class Plan(active: Boolean = false, current: Option[Current] = None) derives ReadWriter

  case class Seat(active: Int = 0, waiting: Int = 0) derives ReadWriter

  case class Person(name: String = "", self: Boolean = false) derives ReadWriter

  case class Usage(
      days: Int,
      fresh: Long = 0L,
      cached: Long = 0L,
      output: Long = 0L,
      covered: Long = 0L,
      @key("wait_ms") waitMs: Long = 0L
  ) derives ReadWriter

  case class Receipt(@key("period_start") periodStart: String, status: String = "") derives ReadWriter

  case class Workspace(
      rates: ListPrice,
      usage: Usage,
      slots: Int = 0,
      plan: Option[Plan] = None,
      seats: List[Seat] = Nil,
      people: List[Person] = Nil,
      receipts: List[Receipt] = Nil
  ) derives ReadWriter {
    def user: Option[String] = people.find(_.self).map(_.name).filter(_.nonEmpty)

    def monthlyFeeUSD: Option[Double] =
      plan.flatMap(_.current).filter(_.currency == "usd").map(_.monthlyMinor / 100.0)

    def joinedMs: Option[Long] =
      receipts.filter(_.status == "paid").flatMap(r =>
        Try(Instant.parse(r.periodStart).toEpochMilli).toOption
      ).minOption

    def seatStatus(nowMs: Long): Option[SeatStatus] =
      Option.when(seats.nonEmpty)(
        SeatStatus(
          seats.map(_.active).sum,
          slots * seats.size,
          seats.map(_.waiting).sum,
          Option.when(usage.covered > 0L)(usage.waitMs / 1000.0 / usage.covered),
          nowMs
        )
      )
  }

  case class Monitor(id: Long, name: String) derives ReadWriter

  case class MonitorGroup(monitorList: List[Monitor] = Nil) derives ReadWriter

  case class StatusPage(publicGroupList: List[MonitorGroup]) derives ReadWriter {
    def monitor(name: String): Option[Long] = publicGroupList.flatMap(_.monitorList).find(_.name == name).map(_.id)
  }

  case class Beat(status: Int, time: String) derives ReadWriter {
    def atMs: Option[Long] =
      Try(LocalDateTime.parse(time.replace(' ', 'T')).toInstant(ZoneOffset.UTC).toEpochMilli).toOption

    def health: Health = status match {
      case 0 => Health.Down
      case 1 => Health.Up
      case _ => Health.Degraded
    }
  }

  case class Beats(heartbeatList: Map[String, List[Beat]], uptimeList: Map[String, Double] = Map.empty)
      derives ReadWriter

  case class Slice(fromMs: Long, toMs: Long, inputTokens: Long, cachedTokens: Long, outputTokens: Long)
      derives ReadWriter {
    def shareWithin(startMs: Long, endMs: Long): Double =
      if (toMs <= fromMs) { if (toMs >= startMs && toMs < endMs) 1.0 else 0.0 }
      else (math.min(toMs, endMs) - math.max(fromMs, startMs)).max(0L).toDouble / (toMs - fromMs)
  }

  // the provider only reports totals, so history is the increases between reads
  case class Ledger(
      inputTokens: Long,
      cachedTokens: Long,
      outputTokens: Long,
      readMs: Long,
      joinedMs: Long,
      slices: Vector[Slice] = Vector.empty
  ) derives ReadWriter

  case class Reading(inputTokens: Long, cachedTokens: Long, outputTokens: Long, joinedMs: Long, atMs: Long)

  private val HourMs     = 3600000L
  private val UnmergedMs = 24L * HourMs
  private val BucketMs   = 300000L
  private val Buckets    = 72

  private def hourly(slices: Vector[Slice], beforeMs: Long): Vector[Slice] =
    slices.foldLeft(Vector.empty[Slice]) { (done, next) =>
      done.lastOption
        .filter(last => next.toMs < beforeMs && last.toMs == next.fromMs && last.fromMs / HourMs == next.toMs / HourMs)
        .fold(done :+ next) { last =>
          done.init :+ Slice(
            last.fromMs,
            next.toMs,
            last.inputTokens + next.inputTokens,
            last.cachedTokens + next.cachedTokens,
            last.outputTokens + next.outputTokens
          )
        }
    }

  def record(ledger: Option[Ledger], reading: Reading): Ledger = {
    val joinedMs = ledger.fold(reading.joinedMs)(l => math.min(l.joinedMs, reading.joinedMs))
    val input    = (reading.inputTokens - ledger.fold(0L)(_.inputTokens)).max(0L)
    val output   = (reading.outputTokens - ledger.fold(0L)(_.outputTokens)).max(0L)
    val added    = Slice(
      fromMs = ledger.fold(joinedMs)(_.readMs).min(reading.atMs),
      toMs = reading.atMs,
      inputTokens = input,
      cachedTokens = (reading.cachedTokens - ledger.fold(0L)(_.cachedTokens)).max(0L).min(input),
      outputTokens = output
    )
    val slices = ledger.fold(Vector.empty[Slice])(_.slices)
    val next   = if (input == 0L && output == 0L) slices else hourly(slices :+ added, reading.atMs - UnmergedMs)
    Ledger(
      inputTokens = reading.inputTokens,
      cachedTokens = reading.cachedTokens,
      outputTokens = reading.outputTokens,
      readMs = reading.atMs,
      joinedMs = joinedMs,
      slices = next
    )
  }

  private val DeepSeekOffPeak: Rates = Rates(input = 0.15, cachedInput = 0.003, output = 0.6)

  private def isPeak(epochMs: Long): Boolean = {
    val at   = Instant.ofEpochMilli(epochMs).atOffset(ZoneOffset.UTC)
    val hour = at.getHour
    at.getDayOfWeek != DayOfWeek.SATURDAY && at.getDayOfWeek != DayOfWeek.SUNDAY &&
    ((hour >= 1 && hour < 4) || (hour >= 6 && hour < 10))
  }

  def peakFraction(fromMs: Long, toMs: Long): Double =
    if (toMs <= fromMs) { if (isPeak(toMs)) 1.0 else 0.0 }
    else {
      val peakMs = (fromMs / HourMs to (toMs - 1L) / HourMs).filter(hour => isPeak(hour * HourMs)).map { hour =>
        math.min(toMs, (hour + 1L) * HourMs) - math.max(fromMs, hour * HourMs)
      }.sum
      peakMs.toDouble / (toMs - fromMs)
    }

  def spend(slices: Vector[Slice], startMs: Long, endMs: Long, tarka: Rates): TokenSpend = {
    val parts = slices.map(s => s -> s.shareWithin(startMs, endMs)).filter((_, share) => share > 0.0)

    def cost(rates: Rates, s: Slice, share: Double): Double =
      rates.cost((s.inputTokens - s.cachedTokens) * share, s.cachedTokens * share, s.outputTokens * share)

    TokenSpend(
      math.round(parts.map((s, share) => s.inputTokens * share).sum),
      math.round(parts.map((s, share) => s.cachedTokens * share).sum),
      math.round(parts.map((s, share) => s.outputTokens * share).sum),
      parts.map((s, share) => cost(tarka, s, share)).sum,
      parts.map((s, share) => cost(DeepSeekOffPeak, s, share) * (1.0 + peakFraction(s.fromMs, s.toMs))).sum
    )
  }

  private val TrendSliceMs = 6L * HourMs

  def trend(slices: Vector[Slice], startMs: Long, endMs: Long, nowMs: Long): List[Option[Double]] = {
    val current                         = slices.filter(_.toMs >= startMs)
    def tokensBy(untilMs: Long): Double =
      current.map(s => (s.inputTokens + s.outputTokens) * s.shareWithin(startMs, untilMs)).sum
    val total   = tokensBy(endMs)
    val buckets = ((endMs - startMs) / TrendSliceMs).toInt
    val sliceMs = (endMs - startMs).toDouble / buckets
    List.tabulate(buckets) { bucket =>
      Option.when(total > 0.0 && startMs + bucket * sliceMs < nowMs) {
        tokensBy(startMs + ((bucket + 1) * sliceMs).toLong) / total * 100.0
      }
    }
  }

  def throughput(slices: Vector[Slice], readMs: Long): Throughput = {
    val startMs = readMs - Buckets * BucketMs
    val rates   = List.tabulate(Buckets) { bucket =>
      val fromMs = startMs + bucket * BucketMs
      Option.when(slices.headOption.exists(_.fromMs <= fromMs)) {
        val tokens = slices.map(s => s.outputTokens * s.shareWithin(fromMs, fromMs + BucketMs)).sum
        tokens / (BucketMs / 1000.0)
      }
    }
    Throughput(startMs, readMs, rates)
  }

  // the status page checks every 5 minutes, so a check stands until the next one is due
  def availability(beats: List[Beat], dayRatio: Option[Double], readMs: Long): Availability = {
    val timed   = beats.flatMap(beat => beat.atMs.map(_ -> beat.health))
    val startMs = readMs - Buckets * BucketMs
    val checks  = List.tabulate(Buckets) { bucket =>
      val fromMs = startMs + bucket * BucketMs
      val within = timed.filter((at, _) => at >= fromMs && at < fromMs + BucketMs)
      val stands =
        if (within.nonEmpty) within else timed.filter((at, _) => at < fromMs && fromMs - at < BucketMs).takeRight(1)
      stands.map(_._2).maxByOption(_.ordinal)
    }
    Availability(startMs, readMs, checks, dayRatio.map(ratio => PoolProgress.roundTenth(ratio * 100.0)))
  }

  def pools(
      ledger: Ledger,
      workspace: Workspace,
      nowMs: Long,
      availability: Option[Availability] = None
  ): List[Agent.PoolUsage] = {
    val joined  = Instant.ofEpochMilli(ledger.joinedMs).atOffset(ZoneOffset.UTC)
    val cycle   = Agent.monthlyPeriod(joined, nowMs)
    val startMs = cycle.start.toEpochMilli
    val endMs   = cycle.end.toEpochMilli
    val tarka   = workspace.rates.rates
    List(
      Agent.PoolUsage(
        poolId = "cycle",
        poolName = "this cycle",
        windowResetAtEpochMs = endMs,
        remainingFraction = 1.0,
        windowMinutes = ChronoUnit.MINUTES.between(cycle.start, cycle.end),
        autoKickEnabled = false,
        spend = Some(
          spend(ledger.slices, startMs, endMs, tarka).copy(
            monthlyFeeUSD = workspace.monthlyFeeUSD,
            trend = trend(ledger.slices, startMs, endMs, nowMs),
            seats = workspace.seatStatus(nowMs),
            availability = availability
          )
        )
      ),
      Agent.PoolUsage(
        poolId = "member",
        poolName = s"since ${joined.getDayOfMonth} ${joined.getMonth.toString.take(3).toLowerCase.capitalize}",
        windowResetAtEpochMs = 0L,
        remainingFraction = 1.0,
        windowMinutes = 0L,
        autoKickEnabled = false,
        spend = Some(
          spend(ledger.slices, 0L, Long.MaxValue, tarka).copy(throughput =
            Some(throughput(ledger.slices, ledger.readMs))
          )
        )
      )
    )
  }

  case class Pasted(cookie: String, workspaceId: Option[String])

  private val CurlHeader  = "(?:-H|--header)\\s+'([^':]+):\\s*([^']*)'".r
  private val CurlCookie  = "(?:-b|--cookie)\\s+'([^']*)'".r
  private val WorkspaceId = "[0-9A-Fa-f-]{1,64}".r

  def parsePaste(text: String): Option[Pasted] = {
    val trimmed = text.trim
    if (!trimmed.startsWith("curl ")) Some(Pasted(trimmed, None))
    else {
      val headers = CurlHeader.findAllMatchIn(trimmed).map(m => m.group(1).toLowerCase -> m.group(2)).toMap
      headers.get("cookie").orElse(CurlCookie.findFirstMatchIn(trimmed).map(_.group(1))).map { cookie =>
        Pasted(cookie, headers.get("x-tarka-workspace").filter(WorkspaceId.matches(_)))
      }
    }
  }

  def cookieJar(host: String, header: String): Option[String] = {
    val pairs = header.trim
      .replaceFirst("(?i)^cookie\\s*:", "")
      .split(';')
      .toList
      .map(_.trim.split("=", 2))
      .collect {
        case Array(name, value) if (name + value).forall(c => !c.isWhitespace) && name.nonEmpty => name -> value
      }
    Option.when(pairs.nonEmpty) {
      pairs.map((name, value) => s"#HttpOnly_$host\tFALSE\t/\tTRUE\t0\t$name\t$value").mkString("", "\n", "\n")
    }
  }
}

/** Tarka (https://tarkahq.com) flat-rate seats, read through the web console's own endpoints.
  *
  * A seat has no quota window to exhaust, so its pools report tokens and what they would have cost per token. The CLI,
  * API, and MCP server report neither the seat nor cache hits, so this signs in with a pasted session cookie.
  */
class TarkaAgent extends Agent {
  import Agent.*

  override val provider: Provider   = Provider.Tarka
  override val title: String        = "Tarka"
  override val binaryName: String   = "curl"
  override val defaultModel: String = "deepseek-v4.1-flash"

  private val ConsoleUrl = "https://tarkahq.com"
  private val StatusUrl  = "https://status.tarkahq.com/api/status-page"
  private val StatusSlug = "platform"
  private val CookieFile = "tarka-cookies.txt"
  private val LedgerFile = "tarka-usage.json"
  private val ScopeFile  = "tarka-workspace"

  // a session that is renewed by two requests at once can be revoked
  private val requests = Mutex.in[SyncIO, IO].unsafeRunSync()

  override def seedPools(account: Account): List[QuotaPool] = Nil

  override def configDir(profileDir: Path): Path = profileDir

  override protected def profileEnv(profileDir: Path): Map[String, String] = Map.empty

  private def cookieFile(profileDir: Path): Path = profileDir / CookieFile

  private def consoleUrl(account: Account, profileDir: Path): String =
    buildEnv(account, profileDir).get("TARKA_CONSOLE_URL").fold(ConsoleUrl)(_.stripSuffix("/"))

  private def curl(url: String, options: List[String]): IO[ProcessRunner.Result] = {
    val args = List("-sS", "--max-time", "15", "-A", "clankers") ::: options ::: List("-w", "\n%{http_code}", url)
    ProcessRunner.run(ProcessRunner.Command("curl", args), timeout = 20.seconds)
  }

  private def parse[A: Reader](url: String, res: ProcessRunner.Result, hint: String): IO[A] = {
    val path                = URI.create(url).getPath
    val (body, status)      = res.stdout.splitAt(res.stdout.lastIndexOf('\n').max(0))
    def failed(why: String) = IO.raiseError[A](IllegalStateException(s"$path $why"))
    if (res.exitCode != 0) failed(s"failed: ${res.stderr.trim.take(200)}")
    else if (status.trim != "200") failed(s"returned HTTP ${status.trim}$hint")
    else
      decode[A](body).fold {
        val keys = Try(ujson.read(body)).toOption.flatMap(_.objOpt).fold("none")(_.keys.mkString(", "))
        failed(s"returned an unexpected reply with keys: $keys")
      }(IO.pure(_))
  }

  private def get[A: Reader](url: String, jar: Path, workspaceId: Option[String]): IO[A] =
    requests.lock.surround {
      val scope = workspaceId.toList.flatMap(id => List("-H", s"x-tarka-workspace: $id"))
      curl(url, List("-b", jar.toString, "-c", jar.toString) ::: scope)
        .flatTap(_ => Files[IO].setPosixPermissions(jar, Store.DataPermissions).attempt)
    }.flatMap(parse[A](url, _, ", the session cookie may have expired"))

  private def public[A: Reader](url: String): IO[A] = curl(url, List("--compressed")).flatMap(parse[A](url, _, ""))

  private def readAvailability(nowMs: Long): IO[Option[Availability]] = {
    val name = s"Tarka Inference / chat/$defaultModel"
    val read = for {
      page  <- public[TarkaAgent.StatusPage](s"$StatusUrl/$StatusSlug")
      id    <- IO.fromOption(page.monitor(name))(IllegalStateException(s"the status page has no '$name'"))
      beats <- public[TarkaAgent.Beats](s"$StatusUrl/heartbeat/$StatusSlug")
    } yield beats.heartbeatList.get(id.toString).map(
      TarkaAgent.availability(_, beats.uptimeList.get(s"${id}_24"), nowMs)
    )
    read.handleErrorWith(e => io.warn(s"Could not read the Tarka status page: ${e.getMessage}").as(None))
  }

  private def workspace(
      account: Account,
      profileDir: Path,
      jar: Path,
      workspaceId: Option[String],
      days: Int = 30
  ): IO[TarkaAgent.Workspace] =
    get[TarkaAgent.Workspace](s"${consoleUrl(account, profileDir)}/api/billing/workspace?days=$days", jar, workspaceId)

  override def getAuthStatus(account: Account, profileDir: Path): IO[AuthStatusResponse] = {
    val jar = cookieFile(profileDir)
    Files[IO].exists(jar).ifM(
      Store.readText(profileDir / ScopeFile).flatMap(workspace(account, profileDir, jar, _)).map { found =>
        authStatus(
          account,
          profileDir,
          Map.empty,
          loggedIn = true,
          user = found.user,
          subscriptionTier = Option.when(found.plan.exists(_.active))("Unlimited"),
          authMethod = Some(AuthKind.Account)
        )
      }.handleError(authFailed(account, profileDir)(_)),
      IO.pure(authStatus(account, profileDir, Map.empty))
    )
  }

  override def executeKick(account: Account, profileDir: Path, prompt: String, model: String): IO[KickResult] =
    IO.pure(KickResult("", error = Some(s"$title has no quota window to start")))

  override def signInMethods(auth: AuthState): List[AuthMethod] =
    if (auth.loggedIn) Nil else List(AuthMethod.SessionCookie)

  override protected def secretInstructions: String =
    "Sign in to tarkahq.com/console in a private window, so Clankers gets its own session. In the developer tools, " +
      "open the Network tab, right-click the workspace?days=30 request, copy it as cURL, and paste it here. Close " +
      "the window without signing out."

  override protected def submitCredentials(
      account: Account,
      profileDir: Path,
      req: AuthSubmitRequest
  ): IO[ApiMessage] = {
    val host   = URI.create(consoleUrl(account, profileDir)).getHost
    val pasted = req.apiKey.orElse(req.token).flatMap(TarkaAgent.parsePaste(_))
    pasted.flatMap(p => TarkaAgent.cookieJar(host, p.cookie).map(_ -> p.workspaceId)) match {
      case None => IO.pure(ApiMessage("Paste a request copied as cURL, or its Cookie header", success = false))
      case Some((content, workspaceId)) =>
        val candidate = profileDir / s"$CookieFile.new"
        val scope     = profileDir / ScopeFile
        val accept    = Store.writeAtomically(candidate, content) >>
          workspace(account, profileDir, candidate, workspaceId) >>
          workspaceId.fold(deleteQuietly(scope))(Store.writeAtomically(scope, _)) >>
          Files[IO].move(candidate, cookieFile(profileDir), CopyFlags(CopyFlag.ReplaceExisting))
        accept.as(ApiMessage(s"Signed in ${account.id}"))
          .handleError(e => ApiMessage(s"Tarka did not accept the cookie: ${e.getMessage}", success = false))
          .guarantee(deleteQuietly(candidate))
    }
  }

  override protected def signOut(account: Account, profileDir: Path): IO[Unit] =
    deleteQuietly(cookieFile(profileDir)) >> deleteQuietly(profileDir / ScopeFile)

  private def readLedger(file: Path): IO[Option[TarkaAgent.Ledger]] =
    Store.readText(file).flatMap(_.traverse(text => IO(read[TarkaAgent.Ledger](text))))

  private def daysSince(startMs: Long, nowMs: Long): Int =
    math.ceil((nowMs - startMs).toDouble / 1.day.toMillis).toInt

  private def readUsage(account: Account, profileDir: Path): IO[List[PoolUsage]] = {
    val jar        = cookieFile(profileDir)
    val ledgerFile = profileDir / LedgerFile
    for {
      id       <- Store.readText(profileDir / ScopeFile)
      previous <- readLedger(ledgerFile)
      now      <- IO.realTime.map(_.toMillis)
      asked = previous.fold(30)(l => daysSince(l.joinedMs, now).max(30))
      first  <- workspace(account, profileDir, jar, id, asked)
      joined <- IO.fromOption(first.joinedMs)(IllegalStateException("no paid receipt to date the membership from"))
      days = daysSince(joined, now)
      found <- if (days <= first.usage.days) IO.pure(first) else workspace(account, profileDir, jar, id, days)
      _     <- IO.raiseWhen(found.usage.days < days)(
        IllegalStateException(s"Tarka reports ${found.usage.days} days of usage, not the $days since joining")
      )
      ledger = TarkaAgent.record(
        previous,
        TarkaAgent.Reading(
          inputTokens = found.usage.fresh + found.usage.cached,
          cachedTokens = found.usage.cached,
          outputTokens = found.usage.output,
          joinedMs = joined,
          atMs = now
        )
      )
      _            <- Store.writeAtomically(ledgerFile, write(ledger))
      availability <- readAvailability(now)
    } yield TarkaAgent.pools(ledger, found, now, availability)
  }

  override def discoverUsage(account: Account, profileDir: Path): IO[List[PoolUsage]] =
    Files[IO].exists(cookieFile(profileDir)).ifM(
      readUsage(account, profileDir)
        .handleErrorWith(e => io.warn(s"Could not read usage of '${account.id}': ${e.getMessage}").as(Nil)),
      IO.pure(Nil)
    )

  override def importHostCredentials(account: Account, profileDir: Path): IO[Unit] = IO.unit
}
