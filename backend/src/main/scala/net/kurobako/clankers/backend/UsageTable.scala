package net.kurobako.clankers.backend

import net.kurobako.clankers.shared.*

object UsageTable {

  private val UsageHeader =
    List("account", "pool", "window", "used%", "left%", "time%", "pace", "status", "rate", "resets", "kick")

  private def usageRow(accountId: String, pa: PoolAccounting, nowMs: Long): List[String] = {
    val pool     = pa.pool
    val used     = PoolProgress.usedPercent(pool)
    val running  = pool.windowResetAtEpochMs.exists(_ > nowMs)
    val progress = Option.when(running)(PoolProgress.of(pool, pa.windowStatus, nowMs)).flatten
    val status   =
      if (!running) "not-running"
      else if (used.isEmpty) "unknown-usage"
      else if (used.exists(_ >= 100.0)) "exhausted"
      else
        progress.flatMap(_.state).fold("unknown-usage") {
          case PaceState.Ahead   => "ahead"
          case PaceState.Under   => "under"
          case PaceState.OnTrack => "on-track"
        }
    List(
      accountId,
      pool.id,
      Agent.windowLabel(pool.windowMinutes),
      used.fold("?")(Format.decimal(_)),
      used.fold("?")(u => Format.decimal(100.0 - u)),
      progress.fold("-")(p => Format.decimal(p.timeRounded)),
      progress.flatMap(_.delta).fold("-")(d => if (d > 0) s"+${Format.decimal(d)}" else Format.decimal(d)),
      status,
      Format.latestRate(pa.paceHistory).getOrElse("-"),
      pool.windowResetAtEpochMs.fold("-")(reset => if (reset <= nowMs) "lapsed" else Format.countdown(reset - nowMs)),
      if (pool.autoKickEnabled) "auto" else "off"
    )
  }

  private def spendLine(accountId: String, pool: QuotaPool, spend: TokenSpend, nowMs: Long): String = {
    val fee = spend.feePercent.zip(spend.monthlyFeeUSD).map { (percent, fee) =>
      s"Tarka PAYG is ${Format.decimal(percent)}% of the ${Format.usd(fee)} fee"
    }
    val renews = pool.windowResetAtEpochMs.filter(_ > nowMs).map(ms => s"renews in ${Format.countdown(ms - nowMs)}")
    val parts  = List(
      Some(spend.tokenSummary),
      Some(s"${Format.usd(spend.tarkaUSD)} at Tarka PAYG"),
      Some(s"${Format.usd(spend.deepSeekUSD)} at DeepSeek list price"),
      fee,
      spend.seats.map(seats => s"slots ${seats.summary}"),
      renews
    ).flatten
    s"$accountId ${pool.name}: ${parts.mkString(", ")}"
  }

  def render(overview: UnifiedOverview, pollSeconds: Long, nowMs: Long): String = {
    val rows = UsageHeader :: overview.accounts.flatMap { aa =>
      aa.pools.filter(_.pool.spend.isEmpty).sortBy(_.pool.windowMinutes).map(usageRow(aa.account.id, _, nowMs))
    }
    val spent = overview.accounts.flatMap { aa =>
      aa.pools.flatMap(pa => pa.pool.spend.map(spendLine(aa.account.id, pa.pool, _, nowMs)))
    }
    val widths = UsageHeader.indices.map(i => rows.map(_(i).length).max)
    val table  =
      rows.map(cells => (cells.init.zip(widths).map((cell, w) => cell.padTo(w, ' ')) :+ cells.last).mkString("  "))
    val stale = overview.accounts.flatMap { aa =>
      aa.usageFailingSinceEpochMs.map(since => s"! ${aa.account.id}: ${Format.usageUnread(since, nowMs)}")
    }
    val title = s"as of ${formatGmt(nowMs)}, usage re-read every ${Format.every(pollSeconds)}"
    (title :: table ::: spent ::: stale).mkString("", "\n", "\n")
  }
}
