package net.kurobako.clankers.backend

import cats.effect.IO
import cats.effect.Ref
import cats.syntax.all.*
import net.kurobako.clankers.shared.*
import scala.concurrent.duration.*
import scribe.cats.io

@SuppressWarnings(Array("bonsai:constant-argument"))
object KickService {
  case class State(
      enabled: Boolean = true,
      checkIntervalSeconds: Long = 30L,
      totalKicksExecuted: Long = 0L,
      lastCheckEpochMs: Long = 0L,
      lastUsagePollEpochMs: Long = 0L,
      recentKicks: List[KickResponse] = Nil
  )

  private val DisabledDelay = 5.seconds
  private val ResetGraceMs  = 5000L

  def create(
      store: Store,
      usagePollSeconds: Long = 300L,
      retryAfter: FiniteDuration = 5.minutes,
      historySize: Int = 50
  ): IO[KickService] =
    IO.realTime.flatMap { now =>
      Ref.of[IO, State](State(lastUsagePollEpochMs = now.toMillis))
        .map(ref => KickService(store, ref, usagePollSeconds, retryAfter, historySize))
    }

  private def promptFor(account: Account, req: KickRequest): String =
    req.promptOverride.getOrElse {
      if (account.kickPrompt.trim.nonEmpty) account.kickPrompt else Account.DefaultKickPrompt
    }

  private def totalUsage(usages: List[TokenUsage]): Option[TokenUsage] = {
    val total = TokenUsage(
      usages.map(_.inputTokens).sum,
      usages.map(_.outputTokens).sum,
      usages.map(_.totalTokens).sum,
      usages.flatMap(_.costUSD).reduceOption(_ + _)
    )
    Option.when(total.totalTokens > 0L || total.costUSD.isDefined)(total)
  }
}

class KickService(
    store: Store,
    stateRef: Ref[IO, KickService.State],
    val usagePollSeconds: Long,
    retryAfter: FiniteDuration,
    historySize: Int
) {

  private def autoKickPools(accounts: List[Account]): List[(Account, QuotaPool)] =
    for {
      account <- accounts if account.autoKicks
      pool    <- store.poolsOf(account) if pool.autoKickEnabled
    } yield (account, pool)

  def executeKick(accountId: String, req: KickRequest): IO[Either[ApiError, KickResponse]] =
    store.getAccount(accountId).flatMap {
      case None                                            => IO.pure(Left(Store.notFound(accountId)))
      case Some(account) if !account.enabled && !req.force =>
        val message = s"Account '$accountId' is disabled. Pass force=true to override."
        IO.pure(Left(ApiError("DISABLED", message)))
      case Some(account) =>
        IO.realTime.map(_.toMillis).flatMap { now =>
          val considered = store.poolsOf(account).filter(p => p.spend.isEmpty && req.poolId.forall(_ == p.id))
          val due        =
            if (req.force) considered
            else considered.filter(store.computePoolStatus(_, autoKickEnabled = true, nowMs = now).needsKick)
          if (considered.isEmpty) {
            val message = s"No matching pool for account '$accountId' with id '${req.poolId.getOrElse("")}'"
            IO.pure(Left(ApiError("POOL_NOT_FOUND", message)))
          } else if (due.isEmpty) IO.pure(Right(skipped(account, req, now)))
          else kickPools(account, due, req, now).map(Right(_))
        }
    }

  private def skipped(account: Account, req: KickRequest, nowMs: Long): KickResponse = {
    val remaining = store.computeWindowStatus(account, nowMs).remainingMinutes
    KickResponse(
      accountId = account.id,
      provider = account.provider,
      success = true,
      modelUsed = req.modelOverride.getOrElse(store.agents(account.provider).kickModel(account)),
      promptUsed = KickService.promptFor(account, req),
      durationMs = 0L,
      agentResponseSnippet = s"Window(s) active (${remaining}m remaining). Skipped kick as not needed."
    )
  }

  private def kickPool(
      account: Account,
      pool: QuotaPool,
      prompt: String,
      model: String,
      nowMs: Long
  ): IO[(Agent.KickResult, PoolKickResult)] = {
    val agent    = store.agents(account.provider)
    val announce = io.info(
      s"Initiating kick for account '${account.id}' pool '${pool.id}' (${account.provider}) using model '$model'"
    )
    for {
      _       <- announce
      result  <- agent.executeKick(account, store.getProfileDir(account), prompt, model)
      updated <- store.recordKickResult(account.id, result, model, Some(pool.id))
    } yield {
      val window = updated.flatMap(store.poolsOf(_).find(_.id == pool.id)).getOrElse(pool)
      result -> PoolKickResult(
        poolId = pool.id,
        poolName = pool.name,
        model = model,
        success = result.success,
        windowStartedAtEpochMs = window.windowStartedAtEpochMs.getOrElse(nowMs),
        windowResetAtEpochMs = window.windowResetAtEpochMs.getOrElse(nowMs + pool.windowMs),
        tokenUsage = result.tokenUsage,
        error = result.error
      )
    }
  }

  private def kickPools(account: Account, pools: List[QuotaPool], req: KickRequest, nowMs: Long): IO[KickResponse] = {
    val prompt = KickService.promptFor(account, req)
    for {
      kicks <- pools.traverse(pool =>
        kickPool(account, pool, prompt, req.modelOverride.getOrElse(pool.model), nowMs)
      )
      results  = kicks.map((result, _) => result)
      kicked   = kicks.map((_, pool) => pool)
      response = KickResponse(
        accountId = account.id,
        provider = account.provider,
        success = results.forall(_.success),
        modelUsed = kicked.map(_.model).mkString(", "),
        promptUsed = prompt,
        durationMs = results.map(_.durationMs).sum,
        agentResponseSnippet =
          kicks.map((result, pool) => s"[${pool.poolId}]: ${result.responseSnippet}").mkString("\n"),
        poolsKicked = kicked,
        tokenUsage = KickService.totalUsage(results.flatMap(_.tokenUsage)),
        errorMessage = results.flatMap(_.error).headOption
      )
      _ <- stateRef.update { s =>
        s.copy(
          totalKicksExecuted = s.totalKicksExecuted + kicks.size,
          recentKicks = (response :: s.recentKicks).take(historySize)
        )
      }
    } yield response
  }

  def kickAll(force: Boolean = false): IO[List[KickResponse]] =
    for {
      now      <- IO.realTime.map(_.toMillis)
      accounts <- store.listAccounts
      due = accounts.filter(account => force || store.computeWindowStatus(account, now).needsKick)
      kicks <- due.parTraverse(account => executeKick(account.id, KickRequest(force = force)))
    } yield kicks.flatMap(_.toOption)

  private def pollUsageIfDue: IO[Unit] =
    IO.realTime.map(_.toMillis).flatMap { now =>
      stateRef.modify { s =>
        val due = now - s.lastUsagePollEpochMs >= usagePollSeconds * 1000L
        (if (due) s.copy(lastUsagePollEpochMs = now) else s, due)
      }.flatMap { due =>
        store.syncAllAccounts().void
          .handleErrorWith(e => io.warn(s"Usage poll failed: ${e.getMessage}"))
          .whenA(due)
      }
    }

  private def autoKick(account: Account, pool: QuotaPool): IO[Unit] =
    executeKick(account.id, KickRequest(poolId = Some(pool.id))).flatMap {
      case Right(k) if k.success => io.info(s"Auto-kicked pool '${pool.id}' for account '${account.id}'.")
      case Right(k)              =>
        val error = k.errorMessage.getOrElse("unknown")
        io.warn(s"Auto-kick pool '${pool.id}' for account '${account.id}' returned: $error")
      case Left(err) => io.error(s"Auto-kick error for '${account.id}[${pool.id}]': ${err.message}")
    }

  private def kickDuePools: IO[Unit] =
    for {
      now      <- IO.realTime.map(_.toMillis)
      _        <- stateRef.update(_.copy(lastCheckEpochMs = now))
      accounts <- store.listAccounts
      due = autoKickPools(accounts).filter { (_, pool) =>
        store.computePoolStatus(pool, autoKickEnabled = true, nowMs = now).needsKick &&
        !pool.lastKickedAtEpochMs.exists(_ > now - retryAfter.toMillis)
      }
      names = due.map((account, pool) => s"${account.id}[${pool.id}]").mkString(", ")
      _ <- io.info(s"Auto-kicking ${due.size} pool(s): $names").whenA(due.nonEmpty)
      _ <- due.groupBy((account, _) => account.id).values.toList.parTraverse_(_.traverse_(autoKick(_, _)))
    } yield ()

  private def untilNextCheck(checkIntervalSeconds: Long): IO[FiniteDuration] =
    for {
      accounts <- store.listAccounts
      now      <- IO.realTime.map(_.toMillis)
    } yield autoKickPools(accounts)
      .flatMap((_, pool) => pool.windowResetAtEpochMs)
      .filter(_ > now)
      .minOption
      .fold(checkIntervalSeconds.seconds) { reset =>
        (reset - now + KickService.ResetGraceMs)
          .min(checkIntervalSeconds * 1000L)
          .max(KickService.ResetGraceMs)
          .millis
      }

  private def tick: IO[FiniteDuration] =
    pollUsageIfDue >> stateRef.get.flatMap { state =>
      if (!state.enabled) IO.pure(KickService.DisabledDelay)
      else kickDuePools >> untilNextCheck(state.checkIntervalSeconds)
    }

  def schedulerStream: fs2.Stream[IO, Unit] = fs2.Stream.repeatEval(tick.flatMap(IO.sleep(_)))

  def getStatus: IO[KickSchedulerStatus] =
    stateRef.get.map { state =>
      KickSchedulerStatus(
        running = state.enabled,
        checkIntervalSeconds = state.checkIntervalSeconds,
        totalKicksExecuted = state.totalKicksExecuted,
        lastCheckEpochMs = state.lastCheckEpochMs,
        recentKicks = state.recentKicks
      )
    }

  def updateConfig(cfg: KickSchedulerConfig): IO[KickSchedulerStatus] =
    stateRef.update { s =>
      s.copy(enabled = cfg.enabled, checkIntervalSeconds = cfg.checkIntervalSeconds.max(5L))
    } >> getStatus
}
