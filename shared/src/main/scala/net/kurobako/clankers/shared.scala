package net.kurobako.clankers

import java.time.Instant
import java.time.ZoneOffset
import java.time.format.DateTimeFormatter
import scala.util.Try
import sttp.tapir.Schema
import upickle.default.*

object shared {

  val SessionWindowMinutes: Long = 300L
  val WeeklyWindowMinutes: Long  = 10080L

  private val Gmt = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm 'GMT'")

  def formatGmt(epochMs: Long): String =
    Try(Instant.ofEpochMilli(epochMs).atOffset(ZoneOffset.UTC).format(Gmt)).getOrElse(s"${epochMs}ms")

  object Provider {
    given ReadWriter[Provider] = readwriter[String].bimap[Provider](
      _.toString,
      s =>
        Provider.values
          .find(_.toString.equalsIgnoreCase(s))
          .getOrElse(throw IllegalArgumentException(s"Unknown provider '$s'. Valid: ${Provider.values.mkString(", ")}"))
    )
  }

  enum Provider derives Schema {
    case Claude, Codex, Agy, OpenCode, CommandCode, Tarka

    def slug: String = toString.toLowerCase

    def iconFile: String = s"$slug.svg"
  }

  val IconDirectory: String = "icons"

  case class SeatStatus(
      active: Int,
      limit: Int,
      waiting: Int,
      averageWaitSeconds: Option[Double],
      readAtEpochMs: Long
  ) derives ReadWriter, Schema {
    def summary: String = s"$active of $limit active, $waiting waiting"
  }

  case class Throughput(fromMs: Long, toMs: Long, perSecond: List[Option[Double]]) derives ReadWriter, Schema

  enum Health derives ReadWriter, Schema { case Up, Degraded, Down }

  case class Availability(fromMs: Long, toMs: Long, checks: List[Option[Health]], dayPercent: Option[Double])
      derives ReadWriter, Schema

  case class TokenSpend(
      inputTokens: Long,
      cachedTokens: Long,
      outputTokens: Long,
      tarkaUSD: Double,
      deepSeekUSD: Double,
      monthlyFeeUSD: Option[Double] = None,
      trend: List[Option[Double]] = Nil,
      seats: Option[SeatStatus] = None,
      throughput: Option[Throughput] = None,
      availability: Option[Availability] = None
  ) derives ReadWriter, Schema {
    def uncachedTokens: Long = inputTokens - cachedTokens

    def cachedPercent: Long = if (inputTokens > 0L) math.round(cachedTokens * 100.0 / inputTokens) else 0L

    def tokenSummary: String =
      s"${Format.tokens(uncachedTokens)} in, ${Format.tokens(cachedTokens)} cached, ${Format.tokens(outputTokens)} out"

    def feePercent: Option[Double] =
      monthlyFeeUSD.filter(_ > 0.0).map(fee => PoolProgress.roundTenth(tarkaUSD / fee * 100.0))
  }

  case class QuotaPool(
      id: String,
      name: String,
      model: String,
      windowMinutes: Long = SessionWindowMinutes,
      windowStartedAtEpochMs: Option[Long] = None,
      windowResetAtEpochMs: Option[Long] = None,
      lastKickedAtEpochMs: Option[Long] = None,
      remainingFraction: Option[Double] = None,
      autoKickEnabled: Boolean = true,
      spend: Option[TokenSpend] = None
  ) derives ReadWriter, Schema {
    def windowMs: Long = windowMinutes * 60000L
  }

  object Account {
    val DefaultKickPrompt: String = "Reply with only the digit 1."
  }

  case class Account(
      id: String,
      displayName: String,
      provider: Provider,
      enabled: Boolean = true,
      autoKickEnabled: Boolean = true,
      kickModel: Option[String] = None,
      kickPrompt: String = Account.DefaultKickPrompt,
      pools: List[QuotaPool] = Nil,
      customEnv: Map[String, String] = Map.empty,
      profileDir: Option[String] = None
  ) derives ReadWriter, Schema {
    def autoKicks: Boolean = enabled && autoKickEnabled
  }

  case class CreateAccountRequest(
      id: String,
      displayName: String,
      provider: Provider,
      autoKickEnabled: Option[Boolean] = None,
      kickModel: Option[String] = None,
      kickPrompt: Option[String] = None,
      customEnv: Option[Map[String, String]] = None,
      importFromHost: Option[Boolean] = None
  ) derives ReadWriter, Schema

  case class UpdateAccountRequest(
      displayName: Option[String] = None,
      enabled: Option[Boolean] = None,
      autoKickEnabled: Option[Boolean] = None,
      kickModel: Option[String] = None,
      kickPrompt: Option[String] = None,
      customEnv: Option[Map[String, String]] = None
  ) derives ReadWriter, Schema

  case class ApiError(
      code: String,
      message: String
  ) derives ReadWriter, Schema

  case class ApiMessage(
      message: String,
      success: Boolean = true
  ) derives ReadWriter, Schema

  object AuthMethod {
    given ReadWriter[AuthMethod] = readwriter[String].bimap[AuthMethod](
      _.toString,
      s => {
        val normalized = s.replace("_", "").toLowerCase
        AuthMethod.values
          .find(m => m.toString.equalsIgnoreCase(s) || m.toString.toLowerCase == normalized)
          .getOrElse(
            throw IllegalArgumentException(
              s"Unknown auth method '$s'. Valid: ${AuthMethod.values.mkString(", ")}"
            )
          )
      }
    )
  }

  enum AuthMethod derives Schema {
    case DeviceCode, TokenInjection, ApiKey, Interactive, SessionCookie
  }

  case class AuthStartRequest(method: AuthMethod = AuthMethod.DeviceCode) derives ReadWriter, Schema

  enum AuthStep derives ReadWriter, Schema {
    case PasteCode, ShowCode, PasteSecret, Failed
  }

  case class AuthStartResponse(
      accountId: String,
      provider: Provider,
      method: AuthMethod,
      step: AuthStep,
      instructions: String,
      verificationUrl: Option[String] = None,
      userCode: Option[String] = None
  ) derives ReadWriter, Schema

  case class AuthSubmitRequest(
      token: Option[String] = None,
      apiKey: Option[String] = None,
      confirmationCode: Option[String] = None
  ) derives ReadWriter, Schema

  enum AuthKind derives ReadWriter, Schema {
    case Account, ApiKey
  }

  case class AuthState(
      loggedIn: Boolean,
      user: Option[String] = None,
      subscriptionTier: Option[String] = None,
      authMethod: Option[AuthKind] = None
  ) derives ReadWriter, Schema

  case class AuthStatusResponse(
      accountId: String,
      provider: Provider,
      loggedIn: Boolean,
      user: Option[String],
      subscriptionTier: Option[String],
      authMethod: Option[AuthKind],
      configDir: String,
      rawDetails: Map[String, String]
  ) derives ReadWriter, Schema

  case class TokenUsage(
      inputTokens: Long = 0L,
      outputTokens: Long = 0L,
      totalTokens: Long = 0L,
      costUSD: Option[Double] = None
  ) derives ReadWriter, Schema

  case class KickRequest(
      force: Boolean = false,
      poolId: Option[String] = None,
      promptOverride: Option[String] = None,
      modelOverride: Option[String] = None
  ) derives ReadWriter, Schema

  case class PoolKickResult(
      poolId: String,
      poolName: String,
      model: String,
      success: Boolean,
      windowStartedAtEpochMs: Long,
      windowResetAtEpochMs: Long,
      tokenUsage: Option[TokenUsage] = None,
      error: Option[String] = None
  ) derives ReadWriter, Schema

  case class KickResponse(
      accountId: String,
      provider: Provider,
      success: Boolean,
      modelUsed: String,
      promptUsed: String,
      durationMs: Long,
      agentResponseSnippet: String,
      poolsKicked: List[PoolKickResult] = Nil,
      tokenUsage: Option[TokenUsage] = None,
      errorMessage: Option[String] = None
  ) derives ReadWriter, Schema

  case class KickResultSummary(
      timestampEpochMs: Long,
      success: Boolean,
      modelUsed: String,
      durationMs: Long,
      responseSnippet: String,
      tokenUsage: Option[TokenUsage] = None,
      error: Option[String] = None
  ) derives ReadWriter, Schema

  case class KickSchedulerConfig(
      enabled: Boolean,
      checkIntervalSeconds: Long
  ) derives ReadWriter, Schema

  case class KickSchedulerStatus(
      running: Boolean,
      checkIntervalSeconds: Long,
      totalKicksExecuted: Long,
      lastCheckEpochMs: Long,
      recentKicks: List[KickResponse]
  ) derives ReadWriter, Schema

  case class WindowStatus(
      isActive: Boolean,
      windowStartedAtEpochMs: Option[Long],
      windowResetAtEpochMs: Option[Long],
      remainingMinutes: Long,
      elapsedPercent: Double,
      needsKick: Boolean
  ) derives ReadWriter, Schema

  case class PoolAccounting(
      pool: QuotaPool,
      windowStatus: WindowStatus,
      paceHistory: List[Option[Double]] = Nil,
      usedHistory: List[Option[Double]] = Nil
  ) derives ReadWriter, Schema

  case class AccountAccounting(
      account: Account,
      windowStatus: WindowStatus,
      pools: List[PoolAccounting] = Nil,
      authState: AuthState,
      lastKickResult: Option[KickResultSummary],
      usageFailingSinceEpochMs: Option[Long] = None,
      signIns: List[AuthMethod] = Nil
  ) derives ReadWriter, Schema

  case class UnifiedOverview(
      totalAccounts: Int,
      activeWindows: Int,
      accountsNeedingKick: Int,
      accounts: List[AccountAccounting],
      uptimeSeconds: Long,
      schedulerActive: Boolean,
      schedulerCheckIntervalSeconds: Long
  ) derives ReadWriter, Schema

  case class SystemHealthResponse(
      status: String,
      uptimeSeconds: Long,
      binaries: Map[String, String],
      dataDir: String
  ) derives ReadWriter, Schema

  object LogEntry {
    val Retained: Int = 2000
  }

  case class LogEntry(epochMs: Long, level: String, message: String) derives ReadWriter, Schema

  enum PaceState {
    case OnTrack, Ahead, Under
  }

  object PoolProgress {

    def roundTenth(value: Double): Double = math.round(value * 10.0) / 10.0

    def roundPercent(percent: Double): Double = roundTenth(math.min(100.0, math.max(0.0, percent)))

    def state(delta: Double, thresholdPoints: Double = 5.0): PaceState =
      if (delta > thresholdPoints) PaceState.Ahead
      else if (delta < -thresholdPoints) PaceState.Under
      else PaceState.OnTrack

    def usedPercent(pool: QuotaPool): Option[Double] =
      pool.remainingFraction.map(fraction => roundPercent(100.0 - fraction * 100.0))

    def percentElapsed(elapsedMs: Long, lengthMs: Long): Double =
      math.min(100.0, elapsedMs.max(0L).toDouble / lengthMs.max(1L).toDouble * 100.0)

    def elapsedPercent(pool: QuotaPool, window: WindowStatus, nowMs: Long): Option[Double] =
      pool.windowResetAtEpochMs.map { reset =>
        val start = pool.windowStartedAtEpochMs.filter(_ < reset).orElse {
          Option.when(pool.windowMinutes > 0)(reset - pool.windowMs)
        }
        start.fold(window.elapsedPercent)(start => percentElapsed(nowMs - start, reset - start))
      }

    def of(pool: QuotaPool, window: WindowStatus, nowMs: Long): Option[PoolProgress] =
      elapsedPercent(pool, window, nowMs).map(elapsed => PoolProgress(elapsed, usedPercent(pool)))
  }

  case class PoolProgress(timePercent: Double, usedPercent: Option[Double]) {
    def timeRounded: Double = PoolProgress.roundPercent(timePercent)

    def delta: Option[Double] = usedPercent.map(used => PoolProgress.roundTenth(used - timeRounded))

    def state: Option[PaceState] = delta.map(PoolProgress.state(_))
  }

  case class PoolKey(accountId: String, poolId: String) derives ReadWriter, Schema

  case class UiSettings(
      showReset: Boolean = true,
      showPace: Boolean = true,
      showTrend: Boolean = true,
      showRate: Boolean = true,
      showSync: Boolean = true,
      showModel: Boolean = false,
      showAccount: Boolean = false,
      showScheduler: Boolean = false,
      showKick: Boolean = false,
      compact: Boolean = false,
      refreshMins: Int = 1,
      hidden: Set[PoolKey] = Set.empty,
      accountOrder: List[String] = Nil
  ) derives ReadWriter, Schema

  object Format {

    def decimal(value: Double): String = {
      val tenths = math.round(math.abs(value) * 10.0)
      s"${if (value < 0 && tenths > 0) "-" else ""}${tenths / 10}.${tenths % 10}"
    }

    def usd(value: Double): String = {
      val cents = math.round(value * 100.0)
      s"$$${cents / 100}.${(cents % 100) / 10}${cents % 10}"
    }

    def tokens(count: Long): String =
      if (count >= 10000000L) s"${math.round(count / 1e6)}M"
      else if (count >= 1000000L) s"${decimal(count / 1e6)}M"
      else s"${decimal(count / 1e3)}k"

    def latestRate(pace: List[Option[Double]]): Option[String] = pace.flatten.lastOption.map(v => s"${decimal(v)}x")

    def countdown(ms: Long): String = {
      val minutes = ms / 60000L
      val parts   = List(minutes / 1440 -> "d", (minutes % 1440) / 60 -> "h", minutes % 60 -> "m")
        .collect { case (n, unit) if n > 0 => s"$n$unit" }
      if (parts.isEmpty) "under 1m" else parts.mkString(" ")
    }

    def every(seconds: Long): String =
      if (seconds > 0 && seconds % 3600 == 0) s"${seconds / 3600}h"
      else if (seconds > 0 && seconds % 60 == 0) s"${seconds / 60}m"
      else s"${seconds}s"

    def usageUnread(sinceMs: Long, nowMs: Long): String =
      s"Couldn't read usage for ${countdown(nowMs - sinceMs)}. These figures may be out of date."
  }
}
