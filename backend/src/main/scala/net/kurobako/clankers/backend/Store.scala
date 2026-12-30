package net.kurobako.clankers.backend

import cats.effect.IO
import cats.effect.Ref
import cats.effect.std.Mutex
import cats.syntax.all.*
import fs2.io.file.CopyFlag
import fs2.io.file.CopyFlags
import fs2.io.file.Files
import fs2.io.file.Flag
import fs2.io.file.Flags
import fs2.io.file.Path
import fs2.io.file.PosixPermission
import fs2.io.file.PosixPermissions
import net.kurobako.clankers.shared.*
import scala.concurrent.duration.*
import scala.util.Try
import scala.util.control.NonFatal
import scribe.cats.io
import upickle.default.*

object Store {
  private val AccountsFileName         = "accounts.json"
  private val UsageFileName            = "usage-history.jsonl"
  private val UiSettingsFileName       = "ui-settings.json"
  private val TempSuffix               = ".tmp"
  private val DataFileNames            = List(AccountsFileName, UsageFileName, UiSettingsFileName)
  private[backend] val DataPermissions = PosixPermissions(PosixPermission.OwnerRead, PosixPermission.OwnerWrite)

  case class State(
      accounts: Map[String, Account] = Map.empty,
      lastKicks: Map[String, KickResultSummary] = Map.empty,
      authCache: Map[String, AuthState] = Map.empty,
      usage: Map[(String, String), Vector[UsagePace.Sample]] = Map.empty,
      paced: Map[(String, String), Paced] = Map.empty,
      unsavedUsage: Vector[UsagePace.Entry] = Vector.empty,
      usageFailingSince: Map[String, Long] = Map.empty
  )

  case class Paced(
      samples: Vector[UsagePace.Sample],
      startMs: Long,
      resetMs: Long,
      pace: List[Option[Double]],
      used: List[Option[Double]]
  )

  object UsagePace {
    case class Sample(epochMs: Long, usedPercent: Double, resetEpochMs: Long) derives ReadWriter

    case class Entry(account: String, pool: String, sample: Sample) derives ReadWriter

    private case class Climb(fromMs: Long, toMs: Long, percent: Double) {
      def overlapMs(from: Double, to: Double): Double =
        (math.min(toMs.toDouble, to) - math.max(fromMs.toDouble, from)).max(0.0)

      def percentWithin(overlap: Double): Double = percent / (toMs - fromMs) * overlap
    }
  }

  // providers report the same reset a second or so apart between reads
  case class UsagePace(buckets: Int = 24, sameWindowToleranceMs: Long = 60000L) {
    import UsagePace.Climb
    import UsagePace.Sample

    private def sameReset(a: Long, b: Long): Boolean = (a - b).abs <= sameWindowToleranceMs

    private def climbs(samples: Seq[Sample], fromMs: Long, toMs: Long): Seq[Climb] = {
      val ordered = samples.sortBy(_.epochMs)
      ordered.zip(ordered.drop(1)).collect {
        case (a, b)
            if b.epochMs > a.epochMs && b.epochMs > fromMs && a.epochMs < toMs &&
              b.usedPercent >= a.usedPercent && sameReset(a.resetEpochMs, b.resetEpochMs) =>
          Climb(a.epochMs, b.epochMs, b.usedPercent - a.usedPercent)
      }
    }

    def series(samples: Seq[Sample], windowStartMs: Long, windowEndMs: Long): List[Option[Double]] = {
      val windowMs = (windowEndMs - windowStartMs).max(1L).toDouble
      val sliceMs  = windowMs / buckets
      val inWindow = climbs(samples, windowStartMs, windowEndMs)
      List.tabulate(buckets) { slice =>
        val from    = windowStartMs + slice * sliceMs
        val covered = inWindow.map(c => c -> c.overlapMs(from, from + sliceMs)).filter((_, ms) => ms > 0.0)
        Option.when(covered.nonEmpty) {
          val percent = covered.map((climb, ms) => climb.percentWithin(ms)).sum
          percent / covered.map((_, ms) => ms).sum * windowMs / 100.0
        }
      }
    }

    def usedSeries(samples: Seq[Sample], windowStartMs: Long, windowEndMs: Long): List[Option[Double]] = {
      val sliceMs = (windowEndMs - windowStartMs).max(1L).toDouble / buckets
      val bySlice = samples
        .filter(s => s.epochMs >= windowStartMs && s.epochMs < windowEndMs && sameReset(s.resetEpochMs, windowEndMs))
        .groupBy(s => ((s.epochMs - windowStartMs) / sliceMs).toInt)
      List.tabulate(buckets)(slice => bySlice.get(slice).map(_.maxBy(_.epochMs).usedPercent))
    }
  }

  def notFound(accountId: String): ApiError = ApiError("NOT_FOUND", s"Account '$accountId' not found")

  def authState(status: AuthStatusResponse): AuthState =
    AuthState(status.loggedIn, status.user, status.subscriptionTier, status.authMethod)

  def readText(path: Path): IO[Option[String]] =
    Files[IO].exists(path).ifM(Files[IO].readUtf8(path).compile.string.map(Some(_)), IO.none)

  private def removeStaleTempFiles(dataDir: Path): IO[Unit] =
    Files[IO].list(dataDir)
      .filter { path =>
        val name = path.fileName.toString
        name.endsWith(TempSuffix) && DataFileNames.exists(name.startsWith(_))
      }
      .evalMap(Files[IO].deleteIfExists(_))
      .compile
      .drain

  private[backend] def writeAtomically(target: Path, content: String): IO[Unit] =
    writeAtomically(target, fs2.Stream.emit(content))

  private def writeAtomically(target: Path, content: fs2.Stream[IO, String]): IO[Unit] =
    Files[IO]
      .tempFile(target.parent, target.fileName.toString, TempSuffix, None)
      .use { temp =>
        Files[IO].setPosixPermissions(temp, DataPermissions) >>
          content.through(Files[IO].writeUtf8(temp, Flags(Flag.Write, Flag.Sync))).compile.drain >>
          Files[IO].move(temp, target, CopyFlags(CopyFlag.AtomicMove, CopyFlag.ReplaceExisting))
      }

  private def usageFile(dataDir: Path): Path = dataDir / UsageFileName

  private def loadUsage(file: Path, accounts: Set[String], sinceMs: Long): IO[Vector[UsagePace.Entry]] =
    Files[IO].exists(file).ifM(
      Files[IO]
        .readUtf8Lines(file)
        .mapFilter(line => Try(read[UsagePace.Entry](line)).toOption)
        .filter(e => accounts(e.account) && e.sample.epochMs >= sinceMs)
        .compile
        .toVector
        .flatTap { kept =>
          writeAtomically(file, fs2.Stream.emits(kept).chunkLimit(1024).unchunks.map(write(_) + "\n"))
        },
      IO.pure(Vector.empty)
    )

  private def applyUsage(pool: QuotaPool, usage: Agent.PoolUsage, nowMs: Long): QuotaPool = {
    val updated = pool.copy(
      name = usage.poolName,
      model = usage.model.getOrElse(pool.model),
      windowMinutes = usage.windowMinutes,
      remainingFraction = Option.when(usage.spend.isEmpty)(usage.remainingFraction),
      autoKickEnabled = usage.autoKickEnabled,
      spend = usage.spend
    )
    if (usage.windowMinutes == 0L) updated.copy(windowStartedAtEpochMs = None, windowResetAtEpochMs = None)
    else if (!usage.notStarted(nowMs))
      updated.copy(
        windowStartedAtEpochMs = Some(usage.windowResetAtEpochMs - updated.windowMs),
        windowResetAtEpochMs = Some(usage.windowResetAtEpochMs)
      )
    else if (pool.lastKickedAtEpochMs.exists(_ >= nowMs - Agent.ClockToleranceMs)) updated
    else updated.copy(windowStartedAtEpochMs = None, windowResetAtEpochMs = None)
  }

  // a provider may omit an idle limit, so a missing kickable pool goes only once its window should be running
  def mergePools(
      existing: List[QuotaPool],
      discovered: List[Agent.PoolUsage],
      nowMs: Long,
      defaultModel: String,
      untracked: Set[String] = Set.empty
  ): List[QuotaPool] = {
    val reported = discovered.reverseIterator.map(d => d.poolId -> d).toMap
    val known    = existing.map(_.id).toSet
    val retained = existing.flatMap { pool =>
      reported.get(pool.id) match {
        case Some(usage) => Some(applyUsage(pool, usage, nowMs))
        case None        =>
          Option.when(
            untracked(pool.id) || (pool.autoKickEnabled && !pool.windowResetAtEpochMs.exists(_ > nowMs))
          )(pool)
      }
    }
    val added = discovered.filterNot(d => known(d.poolId)).map { d =>
      applyUsage(QuotaPool(id = d.poolId, name = d.poolName, model = d.model.getOrElse(defaultModel)), d, nowMs)
    }
    retained ++ added
  }

  def usageFailing(failing: Map[String, Long], accountId: String, nowMs: Long): Map[String, Long] =
    failing.updatedWith(accountId)(_.orElse(Some(nowMs)))

  private def candidatePools(pools: List[QuotaPool]): List[QuotaPool] = {
    val timed    = pools.filter(_.windowMinutes > 0L)
    val kickable = timed.filter(_.autoKickEnabled)
    if (kickable.nonEmpty) kickable else timed
  }

  private def earliestReset(pools: List[QuotaPool]): Option[Long] = pools.flatMap(_.windowResetAtEpochMs).minOption

  private def elapsedPercent(startMs: Long, resetMs: Long, nowMs: Long): Double =
    PoolProgress.roundTenth(PoolProgress.percentElapsed(nowMs - startMs, resetMs - startMs))

  def agentFor(provider: Provider): Agent = provider match {
    case Provider.Claude      => ClaudeAgent
    case Provider.Codex       => CodexAgent
    case Provider.Agy         => AgyAgent
    case Provider.OpenCode    => OpenCodeAgent
    case Provider.CommandCode => CommandCodeAgent
    case Provider.Tarka       => TarkaAgent
  }

  def binaries(agents: Provider => Agent): List[(Provider, Option[Path])] =
    Provider.values.toList.map(provider => provider -> agents(provider).resolveBinary())

  private def seededAccounts(agents: Provider => Agent): List[Account] =
    Provider.values.toList.map { provider =>
      val agent = agents(provider)
      Account(
        id = s"${provider.slug}-primary",
        displayName = s"${agent.title} Primary",
        provider = provider,
        kickModel = Some(agent.defaultModel).filter(_.nonEmpty)
      )
    }

  private def loadAccounts(file: Path): IO[Option[List[Account]]] =
    readText(file).flatMap(_.traverse { content =>
      IO(read[List[Account]](content)).adaptError { case NonFatal(e) =>
        IllegalStateException(s"$file is corrupt, fix or remove it: ${e.getMessage}", e)
      }
    })

  def init(
      dataDir: Path,
      startTime: Long,
      agents: Provider => Agent = agentFor,
      usageRetention: FiniteDuration = 35.days,
      pace: UsagePace = UsagePace()
  ): IO[Store] =
    for {
      _      <- Files[IO].createDirectories(dataDir)
      _      <- Files[IO].createDirectories(dataDir / "profiles")
      _      <- removeStaleTempFiles(dataDir)
      loaded <- loadAccounts(dataDir / AccountsFileName).map(_.filter(_.nonEmpty))
      accounts = loaded.getOrElse(seededAccounts(agents))
      usage <- loadUsage(usageFile(dataDir), accounts.map(_.id).toSet, startTime - usageRetention.toMillis)
      ref   <- Ref.of[IO, State](
        State(
          accounts = accounts.map(a => a.id -> a).toMap,
          usage = usage.groupMap(e => (e.account, e.pool))(_.sample)
        )
      )
      saveLock <- Mutex[IO]
      store = Store(dataDir, ref, saveLock, agents, startTime, usageRetention, pace)
      _ <- accounts.traverse_ { account =>
        val profileDir = store.getProfileDir(account)
        Files[IO].createDirectories(profileDir) >>
          agents(account.provider).importHostCredentials(account, profileDir).whenA(loaded.isEmpty)
      }
      _ <- store.persistCurrent.whenA(loaded.isEmpty)
    } yield store
}

class Store(
    val dataDir: Path,
    stateRef: Ref[IO, Store.State],
    saveLock: Mutex[IO],
    val agents: Provider => Agent,
    val startTimeEpochMs: Long,
    usageRetention: FiniteDuration,
    pace: Store.UsagePace
) {
  import Store.UsagePace

  private val accountsFile: Path    = dataDir / Store.AccountsFileName
  private val profilesBaseDir: Path = dataDir / "profiles"
  private val uiSettingsFile: Path  = dataDir / Store.UiSettingsFileName

  def readUiSettings: IO[Option[UiSettings]] =
    Store.readText(uiSettingsFile).map(_.flatMap(json => Try(read[UiSettings](json)).toOption))

  def writeUiSettings(settings: UiSettings): IO[Unit] =
    saveLock.lock.surround(Store.writeAtomically(uiSettingsFile, write(settings)))

  def getProfileDir(account: Account): Path =
    account.profileDir.filter(_.trim.nonEmpty).fold(profilesBaseDir / account.id)(Path(_)).absolute

  private def writeAccounts(accounts: Map[String, Account]): IO[Unit] =
    Store.writeAtomically(accountsFile, write(accounts.values.toList.sortBy(_.id), indent = 2))

  private def persistCurrent: IO[Unit] = saveLock.lock.surround(stateRef.get.flatMap(s => writeAccounts(s.accounts)))

  private def persistOrWarn: IO[Unit] =
    persistCurrent.handleErrorWith(e => io.warn(s"Failed to write accounts file: ${e.getMessage}"))

  private def saved[A](value: A): IO[Either[ApiError, A]] =
    persistCurrent.as(Right(value)).handleErrorWith { e =>
      val message = s"The change is live but was not saved to $accountsFile: ${e.getMessage}"
      io.warn(message).as(Left(ApiError("SAVE_FAILED", message)))
    }

  private def saveUsage: IO[Unit] =
    saveLock.lock.surround {
      stateRef.get.map(_.unsavedUsage).flatMap { entries =>
        fs2.Stream.emits(entries.map(write(_)))
          .through(Files[IO].writeUtf8Lines(Store.usageFile(dataDir), Flags.Append))
          .compile
          .drain >> stateRef.update(s => s.copy(unsavedUsage = s.unsavedUsage.drop(entries.size)))
      }
    }.handleErrorWith(e => io.warn(s"Failed to write usage history: ${e.getMessage}"))

  def listAccounts: IO[List[Account]] =
    stateRef.get.map(_.accounts.values.toList.sortBy(_.id))

  def getAccount(id: String): IO[Option[Account]] =
    stateRef.get.map(_.accounts.get(id))

  def poolsOf(account: Account): List[QuotaPool] = agents(account.provider).pools(account)

  def createAccount(req: CreateAccountRequest): IO[Either[ApiError, Account]] = {
    val conflict = ApiError("CONFLICT", s"Account '${req.id}' already exists")
    getAccount(req.id).flatMap {
      case Some(_) => IO.pure(Left(conflict))
      case None    =>
        val agent   = agents(req.provider)
        val account = Account(
          id = req.id,
          displayName = req.displayName,
          provider = req.provider,
          autoKickEnabled = req.autoKickEnabled.getOrElse(true),
          kickModel = req.kickModel.orElse(Some(agent.defaultModel).filter(_.nonEmpty)),
          kickPrompt = req.kickPrompt.getOrElse(Account.DefaultKickPrompt),
          customEnv = req.customEnv.getOrElse(Map.empty)
        )
        val profileDir = getProfileDir(account)
        val setup      = Files[IO].createDirectories(profileDir) >>
          agent.importHostCredentials(account, profileDir).whenA(req.importFromHost.contains(true))

        setup >> stateRef.modify { s =>
          if (s.accounts.contains(account.id)) (s, false)
          else (s.copy(accounts = s.accounts.updated(account.id, account)), true)
        }.flatMap { created =>
          if (created) saved(account) else IO.pure(Left(conflict))
        }
    }
  }

  def updateAccount(id: String, req: UpdateAccountRequest): IO[Either[ApiError, Account]] =
    stateRef.modify { s =>
      s.accounts.get(id) match {
        case None          => (s, None)
        case Some(account) =>
          val updated = account.copy(
            displayName = req.displayName.getOrElse(account.displayName),
            enabled = req.enabled.getOrElse(account.enabled),
            autoKickEnabled = req.autoKickEnabled.getOrElse(account.autoKickEnabled),
            kickModel = req.kickModel.orElse(account.kickModel),
            kickPrompt = req.kickPrompt.getOrElse(account.kickPrompt),
            customEnv = req.customEnv.getOrElse(account.customEnv)
          )
          (s.copy(accounts = s.accounts.updated(id, updated)), Some(updated))
      }
    }.flatMap {
      case None          => IO.pure(Left(Store.notFound(id)))
      case Some(updated) => saved(updated)
    }

  def deleteAccount(id: String): IO[Either[ApiError, Unit]] =
    stateRef.modify { s =>
      val next = s.copy(
        accounts = s.accounts - id,
        lastKicks = s.lastKicks - id,
        authCache = s.authCache - id,
        usageFailingSince = s.usageFailingSince - id
      )
      (next, s.accounts.contains(id))
    }.flatMap { existed =>
      if (existed) saved(()) else IO.pure(Left(Store.notFound(id)))
    }

  def recordKickResult(
      id: String,
      result: Agent.KickResult,
      modelUsed: String,
      poolId: Option[String] = None
  ): IO[Option[Account]] =
    IO.realTime.map(_.toMillis).flatMap { now =>
      stateRef.modify { s =>
        s.accounts.get(id) match {
          case None          => (s, None)
          case Some(account) =>
            val pools  = poolsOf(account)
            val target = poolId.orElse(pools.headOption.map(_.id))

            val updatedPools = pools.map { p =>
              if (!target.contains(p.id)) p
              else if (!result.success) p.copy(lastKickedAtEpochMs = Some(now))
              else
                p.copy(
                  windowStartedAtEpochMs = Some(now),
                  windowResetAtEpochMs = Some(now + p.windowMs),
                  lastKickedAtEpochMs = Some(now),
                  remainingFraction = Option.unless(agents(account.provider).untrackedPools(p.id))(1.0)
                )
            }

            val updated = account.copy(pools = updatedPools)
            val summary = KickResultSummary(
              timestampEpochMs = now,
              success = result.success,
              modelUsed = modelUsed,
              durationMs = result.durationMs,
              responseSnippet = result.responseSnippet,
              tokenUsage = result.tokenUsage,
              error = result.error
            )
            val next = s.copy(
              accounts = s.accounts.updated(id, updated),
              lastKicks = s.lastKicks.updated(id, summary)
            )
            (next, Some(updated))
        }
      }.flatTap(updated => persistOrWarn.whenA(updated.isDefined))
    }

  def computePoolStatus(pool: QuotaPool, autoKickEnabled: Boolean, nowMs: Long): WindowStatus =
    (pool.windowStartedAtEpochMs, pool.windowResetAtEpochMs) match {
      case (Some(start), Some(reset)) if nowMs < reset =>
        val remainingMs = reset - nowMs
        WindowStatus(
          isActive = true,
          windowStartedAtEpochMs = Some(start),
          windowResetAtEpochMs = Some(reset),
          remainingMinutes = remainingMs / 60000L,
          elapsedPercent = Store.elapsedPercent(start, reset, nowMs),
          needsKick = false
        )
      case (start, reset) =>
        WindowStatus(
          isActive = false,
          windowStartedAtEpochMs = start,
          windowResetAtEpochMs = reset,
          remainingMinutes = 0L,
          elapsedPercent = 100.0,
          needsKick = autoKickEnabled && pool.autoKickEnabled
        )
    }

  def computeWindowStatus(account: Account, nowMs: Long): WindowStatus = {
    val candidates = Store.candidatePools(poolsOf(account))
    val statuses   = candidates.map(computePoolStatus(_, account.autoKicks, nowMs))
    val allActive  = statuses.nonEmpty && statuses.forall(_.isActive)

    val minReset    = Store.earliestReset(candidates)
    val minStart    = candidates.flatMap(_.windowStartedAtEpochMs).minOption
    val remainingMs = minReset.fold(0L)(r => (r - nowMs).max(0L))

    WindowStatus(
      isActive = allActive,
      windowStartedAtEpochMs = minStart,
      windowResetAtEpochMs = minReset,
      remainingMinutes = remainingMs / 60000L,
      elapsedPercent = (minStart, minReset) match {
        case (Some(start), Some(reset)) if allActive => Store.elapsedPercent(start, reset, nowMs)
        case _                                       => 100.0
      },
      needsKick = statuses.exists(_.needsKick)
    )
  }

  def syncAccountPools(account: Account): IO[Either[ApiError, Account]] =
    refreshPools(account).flatMap(saved(_)) <* saveUsage

  private def refreshPools(account: Account): IO[Account] = {
    val agent      = agents(account.provider)
    val profileDir = getProfileDir(account)
    (agent.discoverUsage(account, profileDir), IO.realTime.map(_.toMillis)).flatMapN { (discovered, now) =>
      stateRef.modify { s =>
        s.accounts.get(account.id) match {
          case None                                => (s, account)
          case Some(current) if discovered.isEmpty =>
            (s.copy(usageFailingSince = Store.usageFailing(s.usageFailingSince, account.id, now)), current)
          case Some(current) =>
            val pools = Store.mergePools(
              agent.pools(current),
              discovered,
              now,
              agent.kickModel(current),
              agent.untrackedPools
            )
            val updated = current.copy(pools = pools)
            val entries = discovered.filterNot(d => d.notStarted(now) || d.spend.isDefined).map { d =>
              UsagePace.Entry(
                account.id,
                d.poolId,
                UsagePace.Sample(now, (1.0 - d.remainingFraction) * 100.0, d.windowResetAtEpochMs)
              )
            }
            val since = now - usageRetention.toMillis
            val next  = s.copy(
              accounts = s.accounts.updated(account.id, updated),
              usageFailingSince = s.usageFailingSince - account.id,
              usage = entries.foldLeft(s.usage) { (usage, e) =>
                usage.updatedWith((e.account, e.pool)) { samples =>
                  Some(samples.getOrElse(Vector.empty).filter(_.epochMs >= since) :+ e.sample)
                }
              },
              unsavedUsage = s.unsavedUsage ++ entries
            )
            (next, updated)
        }
      }.flatTap(_ => recheckAuth(account, readable = discovered.nonEmpty))
    }
  }

  private def recheckAuth(account: Account, readable: Boolean): IO[Unit] =
    stateRef.get.flatMap { state =>
      refreshAuth(account).void.whenA(state.authCache.get(account.id).exists(_.loggedIn != readable))
    }

  private def refreshAllAccounts(onRefreshed: Account => IO[Unit]): IO[Either[ApiError, Unit]] =
    listAccounts.flatMap {
      _.parTraverse_ { account =>
        refreshPools(account).flatMap(onRefreshed)
          .handleErrorWith(e => io.warn(s"Failed to sync account '${account.id}': ${e.getMessage}"))
      }
    } >> saved(()) <* saveUsage

  def syncAllAccounts(): IO[Either[ApiError, Unit]] = refreshAllAccounts(_ => IO.unit)

  def syncAllAccountsOnBoot(): IO[Either[ApiError, Unit]] =
    refreshAllAccounts { updated =>
      IO.realTime.map(_.toMillis).flatMap { now =>
        val pools = poolsOf(updated).map { p =>
          p.windowResetAtEpochMs match {
            case Some(reset) =>
              val minutes  = ((reset - now) / 60000L).max(0L)
              val fraction = p.remainingFraction.fold("N/A")(f => f"$f%.1f")
              s"${p.name}[${p.id}]: resets in ${minutes}m (fraction: $fraction)"
            case None => s"${p.name}[${p.id}]: unkicked"
          }
        }.mkString(", ")
        io.info(s"Boot discovered usage for account '${updated.id}': $pools")
      }
    }

  def refreshAuth(account: Account): IO[AuthStatusResponse] =
    agents(account.provider).getAuthStatus(account, getProfileDir(account))
      .flatTap(status => updateAuthCache(account.id, Store.authState(status)))

  private def paced(key: (String, String), startMs: Long, resetMs: Long): IO[Store.Paced] =
    stateRef.modify { s =>
      val samples = s.usage.getOrElse(key, Vector.empty)
      s.paced.get(key).filter(p => p.samples.eq(samples) && p.startMs == startMs && p.resetMs == resetMs) match {
        case Some(hit) => (s, hit)
        case None      =>
          val series = pace.series(samples, startMs, resetMs)
          val fresh  = Store.Paced(samples, startMs, resetMs, series, pace.usedSeries(samples, startMs, resetMs))
          (s.copy(paced = s.paced.updated(key, fresh)), fresh)
      }
    }

  private def accounting(account: Account, state: Store.State, auth: AuthState, nowMs: Long): IO[AccountAccounting] =
    poolsOf(account).traverse { p =>
      val status = computePoolStatus(p, account.autoKicks, nowMs)
      (p.windowStartedAtEpochMs, p.windowResetAtEpochMs) match {
        case (Some(start), Some(reset)) =>
          paced((account.id, p.id), start, reset).map(h => PoolAccounting(p, status, h.pace, h.used))
        case _ => IO.pure(PoolAccounting(p, status))
      }
    }.map(accounting(account, state, auth, nowMs, _))

  private def accounting(
      account: Account,
      state: Store.State,
      auth: AuthState,
      nowMs: Long,
      pools: List[PoolAccounting]
  ): AccountAccounting =
    AccountAccounting(
      account,
      computeWindowStatus(account, nowMs),
      pools,
      auth,
      state.lastKicks.get(account.id),
      state.usageFailingSince.get(account.id),
      agents(account.provider).signInMethods(auth)
    )

  def getAccountAccounting(account: Account): IO[AccountAccounting] =
    for {
      now   <- IO.realTime.map(_.toMillis)
      state <- stateRef.get
      auth  <- state.authCache.get(account.id)
        .fold(refreshAuth(account).map(Store.authState(_)))(IO.pure(_))
      result <- accounting(account, state, auth, now)
    } yield result

  def getUnifiedOverview(schedulerActive: Boolean, checkIntervalSecs: Long): IO[UnifiedOverview] =
    for {
      accounts    <- listAccounts
      accountings <- accounts.parTraverse(getAccountAccounting(_))
      now         <- IO.realTime.map(_.toMillis)
    } yield UnifiedOverview(
      totalAccounts = accountings.size,
      activeWindows = accountings.count(_.windowStatus.isActive),
      accountsNeedingKick = accountings.count(_.windowStatus.needsKick),
      accounts = accountings,
      uptimeSeconds = (now - startTimeEpochMs) / 1000L,
      schedulerActive = schedulerActive,
      schedulerCheckIntervalSeconds = checkIntervalSecs
    )

  def updateAuthCache(id: String, state: AuthState): IO[Unit] =
    stateRef.update(s => s.copy(authCache = s.authCache.updated(id, state)))
}
