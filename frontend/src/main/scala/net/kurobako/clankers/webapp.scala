package net.kurobako.clankers

import com.raquo.laminar.api.L.*
import java.time.Instant
import java.time.OffsetDateTime
import java.time.ZoneOffset
import java.time.format.DateTimeFormatter
import java.time.format.DateTimeFormatterBuilder
import java.time.temporal.ChronoField
import net.kurobako.clankers.shared.*
import org.scalajs.dom
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future
import scala.jdk.CollectionConverters.*
import scala.scalajs.js
import scala.util.Try
import scala.util.control.NonFatal
import upickle.default.*

object webapp {

  def main(args: Array[String]): Unit = {
    renderOnDomContentLoaded(dom.document.getElementById("app"), page)
    SettingsStore.load()
    Api.fetchOverview()
    AutoRefresh.schedule()
    val _ = dom.window.setInterval(() => AutoRefresh.tick(), 1000.0)
  }

  private lazy val embedded: Boolean = dom.URLSearchParams(dom.window.location.search).has("embed")

  private def page: HtmlElement =
    if (embedded) div(cls := "app compact embed", Dashboard())
    else fullPage

  private def fullPage: HtmlElement =
    div(
      cls <-- SettingsStore.settingsVar.signal.map(s => if (s.compact) "app compact" else "app"),
      Header(),
      div(
        cls := "layout",
        child <-- AppState.logsOpenVar.signal.map(open => if (open) LogsView() else Dashboard()),
        CustomisePanel()
      ),
      pageFooter
    )

  private def pageFooter: HtmlElement =
    footerTag(
      cls := "footer muted",
      child <-- AppState.overviewVar.signal.combineWith(SettingsStore.settingsVar.signal).map {
        case (Some(ov), settings) if settings.showAccount =>
          span(
            s"${ov.totalAccounts} accounts, ${ov.activeWindows} active windows, ${ov.accountsNeedingKick} need a kick"
          )
        case _ => emptyNode
      },
      a(href := "/docs", target := "_blank", "Swagger docs")
    )

  private def smallButton(text: String, style: String, run: => Unit): HtmlElement =
    button(cls := s"btn small $style", typ := "button", text, onClick --> { _ => run })

  object Wording {

    def percent(value: Double): String = s"${Format.decimal(value)}%"

    def pace(delta: Double): String =
      if (math.round(math.abs(delta) * 10.0) == 0L) "Even"
      else if (delta > 0.0) s"${percent(delta)} over"
      else s"${percent(-delta)} under"

    def resetsIn(resetMs: Long, nowMs: Long): String =
      if (resetMs <= nowMs) "Window expired" else s"Resets in ${Format.countdown(resetMs - nowMs)}"

    def ago(thenMs: Long, nowMs: Long): String = {
      val minutes                     = ((nowMs - thenMs) / 60000L).max(0L)
      def unit(n: Long, name: String) = s"$n $name${if (n == 1) "" else "s"} ago"
      if (minutes < 1) "just now"
      else if (minutes < 60) unit(minutes, "minute")
      else if (minutes < 1440) unit(minutes / 60, "hour")
      else unit(minutes / 1440, "day")
    }
  }

  object Sparkline {

    case class Point(x: Double, y: Double)

    private def clamp(value: Double, max: Double): Double = math.min(max, math.max(0.0, value))

    private def scaleY(fraction: Double, height: Double): Double = (height - 1.0) - fraction * (height - 2.0)

    case class Trend(width: Double = 240.0, height: Double = 36.0) {
      def y(usedPercent: Double): Double = scaleY(clamp(usedPercent, 100.0) / 100.0, height)

      def points(used: List[Option[Double]], elapsedPercent: Double): List[Point] = {
        val slices  = used.size
        val elapsed = clamp(elapsedPercent, 100.0) / 100.0
        val current = math.min(slices - 1, (elapsed * slices).toInt)
        used.zipWithIndex.collect { case (Some(value), i) =>
          val fraction = if (i == current) elapsed else (i + 0.5) / slices
          Point(fraction * width, y(value))
        }
      }
    }

    case class Rate(width: Double = 240.0, height: Double = 28.0, cap: Double = 3.0, steady: Double = 1.0) {
      def y(rate: Double): Double = scaleY(clamp(rate, cap) / cap, height)

      def runs(pace: List[Option[Double]]): List[List[Point]] = {
        val slices        = pace.size
        val (first, rest) = pace.zipWithIndex.foldRight((List.empty[Point], List.empty[List[Point]])) {
          case ((Some(value), i), (run, runs)) => (Point((i + 0.5) / slices * width, y(value)) :: run, runs)
          case ((None, _), (run, runs))        => (Nil, run :: runs)
        }
        (first :: rest).filter(_.nonEmpty)
      }
    }

    // a zero-length line draws as a dot under round caps
    def pointsAttr(points: List[Point]): String = {
      val drawn = if (points.size == 1) points ++ points else points
      drawn.map(p => s"${Format.decimal(p.x)},${Format.decimal(p.y)}").mkString(" ")
    }
  }

  object Clock {

    private val Months =
      Vector("Jan.", "Feb.", "Mar.", "Apr.", "May", "Jun.", "Jul.", "Aug.", "Sep.", "Oct.", "Nov.", "Dec.")

    private def names(first: Long, values: Seq[String]): java.util.Map[java.lang.Long, String] =
      values.zipWithIndex.map((name, i) => Long.box(first + i) -> name).toMap.asJava

    private val Date = DateTimeFormatterBuilder()
      .appendText(ChronoField.MONTH_OF_YEAR, names(1L, Months))
      .appendPattern(" d, h:mm")
      .appendText(ChronoField.AMPM_OF_DAY, names(0L, List("am", "pm")))
      .toFormatter()

    private val Time = DateTimeFormatter.ofPattern("HH:mm:ss")

    // the browser knows the offset of the viewer's zone at any instant, which spares bundling a time zone database
    private def local(epochMs: Long): OffsetDateTime = {
      val minutesBehind = new js.Date(epochMs.toDouble).getTimezoneOffset().toInt
      Instant.ofEpochMilli(epochMs).atOffset(ZoneOffset.ofTotalSeconds(-minutesBehind * 60))
    }

    def now(): Long = System.currentTimeMillis()

    def timeOnly(epochMs: Long): String = Time.format(local(epochMs))

    def hourMinute(epochMs: Long): String = timeOnly(epochMs).take(5)

    def localDate(epochMs: Long): String = Date.format(local(epochMs))
  }

  extension (settings: UiSettings) {
    def forEmbed: UiSettings = settings.copy(
      showRate = false,
      showModel = false,
      showAccount = false,
      showKick = false,
      refreshMins = settings.refreshMins.max(1)
    )

    def inAccountOrder(accounts: List[AccountAccounting]): List[AccountAccounting] = {
      val rank = settings.accountOrder.zipWithIndex.toMap
      accounts.sortBy(aa => rank.getOrElse(aa.account.id, Int.MaxValue))
    }
  }

  object Settings {

    case class Switch(label: String, get: UiSettings => Boolean, set: (UiSettings, Boolean) => UiSettings)

    val Switches: List[Switch] = List(
      Switch("Reset time", _.showReset, (s, on) => s.copy(showReset = on)),
      Switch("Pace difference", _.showPace, (s, on) => s.copy(showPace = on)),
      Switch("Cumulative trend", _.showTrend, (s, on) => s.copy(showTrend = on)),
      Switch("Rate sparkline", _.showRate, (s, on) => s.copy(showRate = on)),
      Switch("Last sync time", _.showSync, (s, on) => s.copy(showSync = on)),
      Switch("Model", _.showModel, (s, on) => s.copy(showModel = on)),
      Switch("Account status", _.showAccount, (s, on) => s.copy(showAccount = on)),
      Switch("Scheduler status", _.showScheduler, (s, on) => s.copy(showScheduler = on)),
      Switch("Kick controls", _.showKick, (s, on) => s.copy(showKick = on)),
      Switch("Compact mode", _.compact, (s, on) => s.copy(compact = on))
    )
  }

  object AppState {

    case class Load(epochMs: Long, synced: Boolean)

    case class PendingSignIn(started: AuthStartResponse, typed: Var[String] = Var(""))

    val signInVar: Var[Map[String, PendingSignIn]] = Var(Map.empty)
    val overviewVar: Var[Option[UnifiedOverview]]  = Var(None)
    val loadingVar: Var[Boolean]                   = Var(false)
    val messageVar: Var[Option[String]]            = Var(None)
    val lastLoadVar: Var[Option[Load]]             = Var(None)
    val panelOpenVar: Var[Boolean]                 = Var(false)
    val logsOpenVar: Var[Boolean]                  = Var(false)
    val logsVar: Var[List[LogEntry]]               = Var(Nil)
  }

  object SettingsStore {

    val settingsVar: Var[UiSettings] = Var(UiSettings())

    def load(): Unit =
      Api.fetchSettings { json =>
        Try(read[UiSettings](json)).foreach { s =>
          settingsVar.set(if (embedded) s.forEmbed else s)
          AutoRefresh.schedule()
        }
      }

    def update(f: UiSettings => UiSettings): Unit = {
      val next = f(settingsVar.now())
      settingsVar.set(next)
      Api.saveSettings(write(next))
    }

    def reset(): Unit = {
      update(_ => UiSettings())
      AutoRefresh.schedule()
    }

    def setVisible(key: PoolKey, visible: Boolean): Unit =
      update(s => s.copy(hidden = if (visible) s.hidden - key else s.hidden + key))

    def moveAccount(ids: List[String], index: Int, by: Int): Unit =
      update(_.copy(accountOrder = ids.updated(index, ids(index + by)).updated(index + by, ids(index))))
  }

  object Api {

    private val SettingsUrl = "/api/ui-settings"

    private val OverviewError = "Error loading overview"

    private def send(method: dom.HttpMethod, url: String, body: Option[String]): Future[dom.Response] = {
      val init = new dom.RequestInit {}
      init.method = method
      body.foreach { json =>
        val headers = dom.Headers()
        headers.append("Content-Type", "application/json")
        init.headers = headers
        init.body = json
      }
      dom.fetch(url, init).toFuture
    }

    private def post(url: String, body: Option[String] = None): Future[(Boolean, String)] =
      send(dom.HttpMethod.POST, url, body).flatMap(res => res.text().toFuture.map(text => (res.ok, text)))

    private def fail(prefix: String)(e: Throwable): Unit = {
      AppState.messageVar.set(Some(s"$prefix: ${e.getMessage}"))
      AppState.loadingVar.set(false)
    }

    private def getText(url: String): Future[String] =
      dom.fetch(url).toFuture.flatMap { res =>
        if (res.ok) res.text().toFuture
        else Future.failed(RuntimeException(s"HTTP ${res.status}: ${res.statusText}"))
      }

    private def readOverview: Future[String] = getText("/api/overview")

    def fetchSettings(onLoaded: String => Unit): Unit = {
      val _ = dom.fetch(SettingsUrl).toFuture.flatMap { res =>
        if (res.ok) res.text().toFuture.map(onLoaded) else Future.unit
      }.recover { case NonFatal(e) => AppState.messageVar.set(Some(s"Error loading settings: ${e.getMessage}")) }
    }

    def saveSettings(json: String): Unit = {
      val _ = send(dom.HttpMethod.PUT, SettingsUrl, Some(json)).map { res =>
        if (!res.ok) AppState.messageVar.set(Some(s"Error saving settings: HTTP ${res.status}"))
      }.recover { case NonFatal(e) => AppState.messageVar.set(Some(s"Error saving settings: ${e.getMessage}")) }
    }

    def fetchLogs(): Unit = {
      val query = AppState.logsVar.now().lastOption.fold("")(last => s"?since=${last.epochMs}")
      val _     = getText(s"/api/logs$query")
        .map(text => AppState.logsVar.update(appendLogs(_, read[List[LogEntry]](text))))
        .recover { case NonFatal(e) => fail("Error loading logs")(e) }
    }

    def appendLogs(kept: List[LogEntry], fetched: List[LogEntry]): List[LogEntry] =
      fetched.headOption.fold(kept) { first =>
        (kept.takeWhile(_.epochMs < first.epochMs) ++ fetched).takeRight(LogEntry.Retained)
      }

    private def loadOverview(synced: Boolean): Future[Unit] =
      readOverview
        .map { text =>
          applyOverview(text, synced)
          AppState.loadingVar.set(false)
        }
        .recover { case NonFatal(e) => fail(OverviewError)(e) }

    def fetchOverview(): Unit = {
      AppState.loadingVar.set(true)
      val _ = loadOverview(synced = false)
    }

    def replaceAccount(overview: UnifiedOverview, updated: AccountAccounting): UnifiedOverview =
      overview.copy(accounts =
        overview.accounts.map(aa => if (aa.account.id == updated.account.id) updated else aa)
      )

    private def syncRow(id: String): Future[Boolean] =
      post(s"/api/accounts/$id/sync")
        .map { (ok, text) =>
          if (ok) {
            val updated = read[AccountAccounting](text)
            AppState.overviewVar.update(_.map(replaceAccount(_, updated)))
          } else AppState.messageVar.set(Some(s"Sync error for $id: ${errorText(text)}"))
          ok
        }
        .recover { case NonFatal(e) =>
          AppState.messageVar.set(Some(s"Sync error for $id: ${e.getMessage}"))
          false
        }

    def syncAll(): Unit = {
      AppState.loadingVar.set(true)
      val ids = AppState.overviewVar.now().toList.flatMap(_.accounts.map(_.account.id))
      val _   = Future.traverse(ids)(syncRow(_)).flatMap(done => loadOverview(done.nonEmpty && done.forall(identity)))
    }

    private def applyOverview(text: String, synced: Boolean): Unit = {
      val overview = read[UnifiedOverview](text)
      val signedIn = overview.accounts.filter(_.authState.loggedIn).map(_.account.id).toSet
      AppState.signInVar.update(_.filterNot((id, pending) => awaitsBrowser(pending) && signedIn(id)))
      AppState.overviewVar.set(Some(overview))
      AppState.lastLoadVar.set(Some(AppState.Load(Clock.now(), synced)))
      clearOverviewError()
    }

    private[clankers] def clearOverviewError(): Unit =
      AppState.messageVar.update(_.filterNot(_.startsWith(s"$OverviewError: ")))

    def awaitsBrowser(pending: AppState.PendingSignIn): Boolean = pending.started.step == AuthStep.ShowCode

    def refreshOverview(): Unit = {
      val _ = readOverview
        .map(applyOverview(_, synced = false))
        .recover { case NonFatal(e) => fail(OverviewError)(e) }
    }

    private def errorText(text: String): String = Try(read[ApiError](text).message).getOrElse(text)

    private def kickMessage(ok: Boolean, text: String): String =
      if (ok) {
        val response = Try(read[KickResponse](text)).toOption
        response.fold("Kick sent") { r =>
          if (r.poolsKicked.nonEmpty) s"Kicked ${r.poolsKicked.map(_.poolName).mkString(", ")} on ${r.accountId}"
          else r.agentResponseSnippet.take(160)
        }
      } else errorText(text)

    def startSignIn(id: String, method: AuthMethod): Unit = {
      val _ = post(s"/api/accounts/$id/auth/start", Some(write(AuthStartRequest(method = method))))
        .map { (ok, text) =>
          if (ok) {
            val started = read[AuthStartResponse](text)
            if (started.step == AuthStep.Failed) AppState.messageVar.set(Some(started.instructions))
            else AppState.signInVar.update(_.updated(id, AppState.PendingSignIn(started)))
          } else AppState.messageVar.set(Some(errorText(text)))
        }
        .recover { case NonFatal(e) => fail("Sign-in error")(e) }
    }

    def cancelSignIn(id: String): Unit = AppState.signInVar.update(_ - id)

    def submitSignIn(id: String, request: AuthSubmitRequest): Unit = {
      AppState.loadingVar.set(true)
      val _ = post(s"/api/accounts/$id/auth/submit", Some(write(request)))
        .map { (ok, text) =>
          val done = if (ok) read[ApiMessage](text) else ApiMessage(errorText(text), success = false)
          AppState.messageVar.set(Some(done.message))
          if (done.success || request.confirmationCode.isDefined) cancelSignIn(id)
          fetchOverview()
        }
        .recover { case NonFatal(e) => fail("Sign-in error")(e) }
    }

    private def act(url: String, errorPrefix: String, body: Option[String] = None)(
        outcome: (Boolean, String) => String
    ): Unit = {
      AppState.loadingVar.set(true)
      val _ = post(url, body)
        .map { (ok, text) =>
          AppState.messageVar.set(Some(outcome(ok, text)))
          fetchOverview()
        }
        .recover { case NonFatal(e) => fail(errorPrefix)(e) }
    }

    def kickAccount(id: String, force: Boolean, poolId: Option[String] = None): Unit =
      act(s"/api/accounts/$id/kick", "Kick error", Some(write(KickRequest(force = force, poolId = poolId))))(
        kickMessage(_, _)
      )

    def kickAll(force: Boolean): Unit =
      act(s"/api/kick/all?force=$force", "Kick all error") { (ok, text) =>
        val done = if (force) "Force kicked all accounts" else "Kicked expired accounts"
        if (ok) done else errorText(text)
      }

    def syncAccount(id: String): Unit =
      act(s"/api/accounts/$id/sync", "Sync error") { (ok, text) =>
        if (ok) s"Synchronised usage for $id" else errorText(text)
      }
  }

  object AutoRefresh {

    val Options: List[(Int, String)] = List(
      0   -> "Off",
      1   -> "Every minute",
      5   -> "Every 5 minutes",
      10  -> "Every 10 minutes",
      15  -> "Every 15 minutes",
      30  -> "Every 30 minutes",
      60  -> "Every hour",
      120 -> "Every 2 hours"
    )

    private val nextVar: Var[Option[Long]] = Var(None)

    private val tickVar: Var[Long] = Var(Clock.now())

    val minuteVar: Var[Long] = Var(Clock.now())

    def schedule(): Unit = {
      val mins = SettingsStore.settingsVar.now().refreshMins
      nextVar.set(Option.when(mins > 0)(Clock.now() + mins * 60000L))
    }

    def tick(pollSeconds: Long = 3L): Unit = {
      val now = Clock.now()
      tickVar.set(now)
      if (now / 60000L != minuteVar.now() / 60000L) minuteVar.set(now)
      val awaiting = AppState.signInVar.now().values.exists(Api.awaitsBrowser(_)) && now / 1000L % pollSeconds == 0L
      if (nextVar.now().exists(_ <= now) && !AppState.loadingVar.now()) { Api.refreshOverview(); schedule() }
      else if (awaiting) Api.refreshOverview()
    }

    def setIntervalMins(mins: Int): Unit = {
      SettingsStore.update(_.copy(refreshMins = mins))
      schedule()
    }

    val nextText: Signal[String] = nextVar.signal.combineWith(tickVar.signal).map {
      case (Some(target), now) =>
        val secs = ((target - now) / 1000L).max(0L)
        if (target <= now) "refreshing..." else if (secs >= 60) s"${secs / 60}m ${secs % 60}s" else s"${secs}s"
      case _ => "off"
    }
  }

  object Header {

    private val syncLabel: Signal[Option[HtmlElement]] =
      AppState.lastLoadVar.signal
        .combineWith(SettingsStore.settingsVar.signal, AutoRefresh.minuteVar.signal)
        .map {
          case (_, settings, _) if !settings.showSync => None
          case (None, _, _)                           => Some(span(cls := "muted", "Loading..."))
          case (Some(load), _, _)                     =>
            val verb = if (load.synced) "Synced" else "Updated"
            Some(
              span(
                cls   := "muted",
                title := Clock.timeOnly(load.epochMs),
                s"$verb ${Wording.ago(load.epochMs, Clock.now())}"
              )
            )
        }

    private val schedulerLabel: Signal[Option[HtmlElement]] =
      AppState.overviewVar.signal.combineWith(SettingsStore.settingsVar.signal).map {
        case (Some(ov), settings) if settings.showScheduler =>
          val text =
            if (ov.schedulerActive) s"Scheduler running, checks every ${Format.every(ov.schedulerCheckIntervalSeconds)}"
            else "Scheduler stopped"
          Some(span(cls := "muted", text))
        case _ => None
      }

    private def panelButton(text: String, open: Var[Boolean]): HtmlElement =
      button(
        cls <-- open.signal.map(shown => if (shown) "btn active" else "btn"),
        typ := "button",
        aria.expanded <-- open.signal,
        text,
        onClick --> { _ => open.update(!_) }
      )

    def apply(): HtmlElement =
      headerTag(
        cls := "header",
        h1(cls := "title", span(aria.hidden := true, "\uD83E\uDD16"), "Clankers"),
        child.maybe <-- syncLabel,
        child.maybe <-- schedulerLabel,
        div(
          cls := "actions",
          button(
            cls := "btn",
            typ := "button",
            disabled <-- AppState.loadingVar.signal,
            child.text <-- AppState.loadingVar.signal.map(loading => if (loading) "Refreshing..." else "Refresh"),
            onClick --> { _ =>
              Api.syncAll()
              AutoRefresh.schedule()
            }
          ),
          panelButton("Logs", AppState.logsOpenVar),
          panelButton("Customise", AppState.panelOpenVar)
        )
      )
  }

  object Dashboard {

    private def visible(settings: UiSettings, aa: AccountAccounting): List[PoolAccounting] =
      aa.pools.filterNot(pa => settings.hidden.contains(PoolKey(aa.account.id, pa.pool.id)))

    private def hiddenCount(settings: UiSettings, ov: UnifiedOverview): Int =
      ov.accounts.map(aa => aa.pools.size - visible(settings, aa).size).sum

    private def hiddenLabel(count: Int): String = s"$count ${if (count == 1) "pool" else "pools"} hidden"

    private def sections(ov: UnifiedOverview, settings: UiSettings, nowMs: Long): List[AccountSection.Model] =
      settings.inAccountOrder(ov.accounts)
        .filter(aa => aa.pools.isEmpty || visible(settings, aa).nonEmpty)
        .map(aa => AccountSection.Model(aa, visible(settings, aa), settings, ov.schedulerActive, nowMs))

    private def footnotes(ov: Option[UnifiedOverview], settings: UiSettings): List[String] =
      ov.fold(List("Loading...")) { ov =>
        val shown  = sections(ov, settings, 0L)
        val hidden = hiddenCount(settings, ov)
        val empty  =
          if (ov.accounts.isEmpty) List("No accounts configured.")
          else if (shown.isEmpty) List("Every pool is hidden. Open Customise to bring some back.")
          else Nil
        empty ++ Option.when(hidden > 0 && shown.nonEmpty)(hiddenLabel(hidden))
      }

    private def notice: Modifier[HtmlElement] =
      child.maybe <-- AppState.messageVar.signal.map(
        _.map { message =>
          p(
            cls  := "notice",
            role := "status",
            span(message),
            button(cls := "link-btn", typ := "button", "Dismiss", onClick --> { _ => AppState.messageVar.set(None) })
          )
        }
      )

    def apply(): HtmlElement = {
      val state = AppState.overviewVar.signal.combineWith(SettingsStore.settingsVar.signal)
      mainTag(
        cls := "main",
        children <--
          state.combineWith(AutoRefresh.minuteVar.signal)
            .map((ov, settings, _) => ov.toList.flatMap(sections(_, settings, Clock.now())))
            .split(m => (m.aa.account.id, m.aa.account.provider)) { case ((id, provider), _, model) =>
              AccountSection(id, provider, model)
            },
        children <-- state.map(footnotes(_, _)).distinct.map(_.map(note => p(cls := "note", note))),
        notice
      )
    }
  }

  object AccountSection {

    case class Model(
        aa: AccountAccounting,
        pools: List[PoolAccounting],
        settings: UiSettings,
        schedulerActive: Boolean,
        nowMs: Long
    )

    private def authKindLabel(kind: AuthKind): String = kind match {
      case AuthKind.Account => "account sign-in"
      case AuthKind.ApiKey  => "API key"
    }

    private def status(aa: AccountAccounting): String = {
      val auth = aa.authState
      val head = if (auth.loggedIn) "Signed in" else "Not signed in"
      val user = auth.user.fold("")(u => s" as $u")
      val rest = List(auth.subscriptionTier, auth.authMethod.map(authKindLabel(_))).flatten
      val win  = if (aa.windowStatus.isActive) "window active" else "window expired"
      (s"$head$user" :: rest ::: List(win)).mkString(", ")
    }

    private def signInLabel(method: AuthMethod): String = method match {
      case AuthMethod.ApiKey | AuthMethod.TokenInjection  => "Add API key"
      case AuthMethod.DeviceCode | AuthMethod.Interactive => "Sign in"
      case AuthMethod.SessionCookie                       => "Add session cookie"
    }

    private def answerField(id: String, pending: AppState.PendingSignIn, kind: String, hint: String)(
        request: String => AuthSubmitRequest
    ): List[HtmlElement] = List(
      input(
        cls         := "text-input",
        typ         := kind,
        placeholder := hint,
        controlled(value <-- pending.typed.signal, onInput.mapToValue --> pending.typed)
      ),
      button(
        cls := "btn small",
        typ := "button",
        "Submit",
        disabled <-- pending.typed.signal.map(_.trim.isEmpty),
        onClick --> { _ => Api.submitSignIn(id, request(pending.typed.now().trim)) }
      )
    )

    private def signIn(id: String, pending: AppState.PendingSignIn): HtmlElement = {
      val started = pending.started
      val answer  = started.step match {
        case AuthStep.PasteCode =>
          answerField(id, pending, "text", "Paste the code shown after signing in") { code =>
            AuthSubmitRequest(confirmationCode = Some(code))
          }
        case AuthStep.PasteSecret =>
          val hint = if (started.method == AuthMethod.SessionCookie) "Copied cURL command" else "API key"
          answerField(id, pending, "password", hint)(key => AuthSubmitRequest(apiKey = Some(key)))
        case AuthStep.ShowCode => started.userCode.toList.map(code => span(cls := "user-code", code))
        case AuthStep.Failed   => Nil
      }
      div(
        cls := "signin",
        p(cls := "note", started.instructions),
        started.verificationUrl.map { url =>
          a(cls := "btn small", href := url, target := "_blank", rel := "noopener", "Open sign-in page")
        },
        answer,
        smallButton("Cancel", "", Api.cancelSignIn(id))
      )
    }

    private def head(model: Model): HtmlElement = {
      val aa       = model.aa
      val settings = model.settings
      val account  = aa.account
      val kickable = settings.showKick && !aa.pools.exists(_.pool.spend.isDefined)
      val signIns  = aa.signIns.map { method =>
        smallButton(signInLabel(method), "warn", Api.startSignIn(account.id, method))
      }
      val actions = signIns ::: List(
        Option.when(settings.showAccount)(smallButton("Sync usage", "", Api.syncAccount(account.id))),
        Option.when(kickable)(
          smallButton("Kick account", "", Api.kickAccount(account.id, force = false))
        ),
        Option.when(kickable)(
          smallButton("Force kick account", "warn", Api.kickAccount(account.id, force = true))
        )
      ).flatten
      div(
        cls := "account-head",
        ProviderLogo(account.provider),
        h2(cls := "account-name", title := account.id, account.displayName),
        if (settings.showAccount) span(cls := "muted", status(aa)) else emptyNode,
        if (kickable) {
          span(
            cls := "muted",
            s"Kick model ${account.kickModel.getOrElse("default")}, prompt '${account.kickPrompt}'"
          )
        } else emptyNode,
        if (actions.nonEmpty) div(cls := "account-actions", actions) else emptyNode
      )
    }

    private def body(model: Model): List[HtmlElement] = {
      val failing = model.aa.usageFailingSinceEpochMs.map { since =>
        p(cls := "note warn-note", Format.usageUnread(since, model.nowMs))
      }
      val pools =
        if (model.pools.isEmpty) p(cls := "note", "No quota pools detected yet.")
        else div(
          cls := "pools",
          model.pools.sortBy(pa => PoolCard.order(pa.pool)).map { pa =>
            PoolCard(model.aa.account, pa, model.settings, model.schedulerActive, model.nowMs)
          }
        )
      failing.toList :+ pools
    }

    def apply(id: String, provider: Provider, model: Signal[Model]): HtmlElement = {
      val changed = model.distinctBy(m => m.copy(nowMs = m.nowMs / 60000L))
      sectionTag(
        cls                     := "account",
        styleProp("--provider") := ProviderLogo.colour(provider),
        styleProp("--columns") <-- model.map(_.pools.size.max(1).min(4).toString).distinct,
        child <-- changed.map(head(_)),
        child <-- AppState.signInVar.signal.map(_.get(id)).distinct.map(_.fold[Node](emptyNode)(signIn(id, _))),
        children <-- changed.map(body(_))
      )
    }
  }

  object PoolCard {

    def order(pool: QuotaPool): Long = if (pool.windowMinutes > 0L) pool.windowMinutes else Long.MaxValue

    def apply(
        account: Account,
        pa: PoolAccounting,
        settings: UiSettings,
        schedulerActive: Boolean,
        nowMs: Long
    ): HtmlElement =
      pa.pool.spend.fold(quotaCard(account, pa, settings, schedulerActive, nowMs))(spendCard(pa, _, settings, nowMs))

    private def spendCard(pa: PoolAccounting, spend: TokenSpend, settings: UiSettings, nowMs: Long): HtmlElement = {
      val pool     = pa.pool
      val progress = PoolProgress.of(pool, pa.windowStatus, nowMs)
      val cycle    = progress.toList.flatMap { prog =>
        List(
          Some(barRow("Time", "time", prog.timeRounded)),
          spend.feePercent.map(barRow("Of fee", "credits", _)),
          Option.when(settings.showTrend)(trendRow(spend.trend, prog.timePercent, guideEnd = 0.0))
        ).flatten
      }
      val renews = resetNote(settings, pool.windowResetAtEpochMs) { ms =>
        if (ms <= nowMs) "Renewing" else s"Renews in ${Format.countdown(ms - nowMs)}"
      }
      articleTag(
        cls := "pool",
        div(
          cls := "pool-head",
          h3(cls := "pool-name", title := pool.id, pool.name),
          spend.monthlyFeeUSD.map(fee => span(cls := "pace", s"${Format.usd(fee)} a month"))
        ),
        cycle,
        amountRow("Tokens", spend.tokenSummary),
        div(
          cls := "prices",
          span("DeepSeek ", b(Format.usd(spend.deepSeekUSD))),
          span("Tarka ", b(Format.usd(spend.tarkaUSD)))
        ),
        div(
          cls := "meta",
          renews,
          span(s"${spend.cachedPercent}% of input cached"),
          spend.seats.flatMap(_.averageWaitSeconds).map(s => span(s"${Format.decimal(s)}s average queue wait"))
        ),
        spend.throughput.map(throughputChart),
        spend.availability.map(availabilityRow)
      )
    }

    private def quotaCard(
        account: Account,
        pa: PoolAccounting,
        settings: UiSettings,
        schedulerActive: Boolean,
        nowMs: Long
    ): HtmlElement = {
      val pool                    = pa.pool
      val progress                = PoolProgress.of(pool, pa.windowStatus, nowMs)
      val ahead                   = progress.exists(_.state.contains(PaceState.Ahead))
      val used                    = PoolProgress.usedPercent(pool)
      val body: List[HtmlElement] = progress.fold {
        List(p(
          cls := "note",
          s"Window not started. ${used.fold("Usage unknown")(u => s"${Wording.percent(u)} used")}."
        ))
      } { prog =>
        List(
          Some(barRow("Time", "time", prog.timeRounded)),
          Some(prog.usedPercent.fold(textRow("Credits", "Usage unknown"))(barRow("Credits", "credits", _))),
          Option.when(settings.showTrend)(trendRow(pa.usedHistory, prog.timePercent)),
          Option.when(settings.showRate)(rateRow(pa.paceHistory))
        ).flatten
      }
      articleTag(
        cls := (if (ahead) "pool ahead" else "pool"),
        div(
          cls := "pool-head",
          h3(cls := "pool-name", title := s"${pool.id}, ${pool.windowMinutes}m window", pool.name),
          if (settings.showPace) paceLabel(progress) else emptyNode
        ),
        body,
        meta(account, pool, settings, schedulerActive, nowMs)
      )
    }

    private def paceLabel(progress: Option[PoolProgress]): HtmlElement =
      progress.fold(span(cls := "pace", "Not started")) { p =>
        p.delta.fold(span(cls := "pace", "Usage unknown")) { delta =>
          span(cls := (if (p.state.contains(PaceState.Ahead)) "pace ahead" else "pace"), Wording.pace(delta))
        }
      }

    private def row(label: String, content: Node, value: Node): HtmlElement =
      div(cls := "row", span(cls := "row-label", label), content, value)

    private def textRow(label: String, text: String): HtmlElement = row(label, span(cls := "empty", text), span())

    private def amountRow(label: String, value: String): HtmlElement =
      div(cls := "row amount", span(cls := "row-label", label), span(cls := "row-value", value))

    private def throughputChart(series: Throughput): HtmlElement = {
      val known                         = series.perSecond.flatten
      val peak                          = known.maxOption.getOrElse(0.0)
      val average                       = if (known.isEmpty) 0.0 else known.sum / known.size
      val latest                        = known.lastOption.getOrElse(0.0)
      val rate                          = Sparkline.Rate(height = 56.0, cap = math.max(peak, 1.0))
      val guide                         = rate.y(average)
      def tokens(value: Double): String =
        if (value < 1000.0) math.round(value).toString else Format.tokens(math.round(value))
      div(
        cls   := "chart",
        title := s"Output tokens per second from all sessions, ${tokens(average)} average",
        div(cls  := "chart-y", span(tokens(peak)), span(tokens(peak / 2.0)), span("0")),
        div(cls  := "chart-plot", chart("spark", rate.width, rate.height, guide, guide, rate.runs(series.perSecond))),
        span(cls := "chart-now row-value rate", s"${tokens(latest)} TPS"),
        div(cls  := "chart-x", span(Clock.hourMinute(series.fromMs)), span(Clock.hourMinute(series.toMs)))
      )
    }

    private def availabilityRow(series: Availability): HtmlElement =
      div(
        cls   := "row availability",
        title := s"Tarka status page checks, ${Clock.hourMinute(series.fromMs)} to ${Clock.hourMinute(series.toMs)}",
        span(cls := "row-label", "Uptime"),
        div(cls  := "checks", series.checks.map(c => span(cls := c.fold("")(_.toString.toLowerCase)))),
        span(cls := "row-value", series.dayPercent.map(Wording.percent(_)))
      )

    private def barRow(label: String, kind: String, percent: Double): HtmlElement =
      row(
        label,
        div(
          cls         := "track",
          aria.hidden := true,
          div(cls := s"fill $kind", styleProp("--w") := s"${math.min(100.0, percent)}%")
        ),
        span(cls := s"row-value $kind", Wording.percent(percent))
      )

    private def chart(
        style: String,
        width: Double,
        height: Double,
        guideFromY: Double,
        guideToY: Double,
        lines: List[List[Sparkline.Point]]
    ): Node =
      svg.svg(
        svg.cls                 := style,
        svg.viewBox             := s"0 0 ${Format.decimal(width)} ${Format.decimal(height)}",
        svg.preserveAspectRatio := "none",
        aria.hidden             := true,
        svg.line(
          svg.cls := "guide",
          svg.x1  := "0",
          svg.y1  := Format.decimal(guideFromY),
          svg.x2  := Format.decimal(width),
          svg.y2  := Format.decimal(guideToY)
        ),
        lines.map(line => svg.polyline(svg.cls := "line", svg.points := Sparkline.pointsAttr(line)))
      )

    private def trendRow(used: List[Option[Double]], elapsedPercent: Double, guideEnd: Double = 100.0): HtmlElement = {
      val trend  = Sparkline.Trend()
      val points = trend.points(used, elapsedPercent)
      if (points.isEmpty) textRow("Trend", "No readings yet")
      else
        row(
          "Trend",
          chart("spark", trend.width, trend.height, trend.y(0.0), trend.y(guideEnd), List(points)),
          span()
        )
    }

    private def rateRow(pace: List[Option[Double]]): HtmlElement = {
      val rate = Sparkline.Rate()
      val runs = rate.runs(pace)
      if (runs.isEmpty) textRow("Rate", "No readings yet")
      else {
        val guide = rate.y(rate.steady)
        row(
          "Rate",
          chart("spark rate", rate.width, rate.height, guide, guide, runs),
          span(cls := "row-value rate", Format.latestRate(pace).getOrElse(""))
        )
      }
    }

    private def kickedThisWindow(pool: QuotaPool): Option[Long] = {
      val halfWindowMs = pool.windowMs / 2
      pool.lastKickedAtEpochMs.filter(kicked => pool.windowStartedAtEpochMs.exists(_ - halfWindowMs <= kicked))
    }

    private def nextKick(pool: QuotaPool, nowMs: Long): String =
      pool.windowResetAtEpochMs.filter(_ > nowMs).fold("next kick soon") { reset =>
        s"next kick in ${Format.countdown(reset - nowMs)}"
      }

    private def kickStatus(pool: QuotaPool, autoKicking: Boolean, nowMs: Long): HtmlElement =
      if (pool.autoKickEnabled) {
        val (state, label) = kickedThisWindow(pool).fold(("none", "Not kicked")) { kicked =>
          ("done", s"Auto kicked ${Wording.ago(kicked, nowMs)}")
        }
        span(cls := s"kick $state", (label :: Option.when(autoKicking)(nextKick(pool, nowMs)).toList).mkString(", "))
      } else span(cls := "kick off", "No auto-kick")

    private def resetNote(settings: UiSettings, resetAtEpochMs: Option[Long])(
        wording: Long => String
    ): Option[HtmlElement] =
      Option.when(settings.showReset)(resetAtEpochMs).flatten.map { ms =>
        val text = wording(ms)
        span(if (embedded) text else s"$text (${Clock.localDate(ms)})", title := formatGmt(ms))
      }

    private def meta(
        account: Account,
        pool: QuotaPool,
        settings: UiSettings,
        schedulerActive: Boolean,
        nowMs: Long
    ): Option[HtmlElement] = {
      val reset       = resetNote(settings, pool.windowResetAtEpochMs)(Wording.resetsIn(_, nowMs))
      val autoKicking = schedulerActive && account.autoKicks
      val status      = Option.when(settings.showReset && !embedded)(kickStatus(pool, autoKicking, nowMs))
      val model       = Option.when(settings.showModel) {
        span(if (pool.autoKickEnabled) s"${pool.model}, auto-kick" else pool.model)
      }
      val kick = Option.when(settings.showKick) {
        button(
          cls        := "btn small",
          typ        := "button",
          aria.label := s"Kick ${pool.name}",
          "Kick",
          onClick --> { _ => Api.kickAccount(account.id, force = false, poolId = Some(pool.id)) }
        )
      }
      val items = List(reset, status, model, kick).flatten
      Option.when(items.nonEmpty)(div(cls := "meta", items))
    }
  }

  object CustomisePanel {

    private case class OrderRow(id: String, name: String, index: Int, ids: List[String])

    private def toggle(text: String, get: UiSettings => Boolean, set: Boolean => Unit): HtmlElement =
      label(
        cls := "check",
        input(
          typ := "checkbox",
          checked <-- SettingsStore.settingsVar.signal.map(get),
          onChange.mapToChecked --> { v => set(v) }
        ),
        span(text)
      )

    private def showToggles: HtmlElement =
      div(
        cls := "group",
        h2(cls := "group-title", "Show on the page"),
        Settings.Switches.map { s =>
          toggle(s.label, s.get, on => SettingsStore.update(s.set(_, on)))
        }
      )

    private def moveButton(row: Signal[OrderRow], text: String, by: Int): HtmlElement =
      button(
        cls := "btn small",
        typ := "button",
        aria.label <-- row.map(r => s"Move ${r.name} ${text.toLowerCase}"),
        text,
        disabled <-- row.map(r => !r.ids.indices.contains(r.index + by)),
        onClick.compose(_.sample(row)) --> { r => SettingsStore.moveAccount(r.ids, r.index, by) }
      )

    private def accountOrder: HtmlElement =
      div(
        cls := "group",
        h2(cls := "group-title", "Account order"),
        children <--
          AppState.overviewVar.signal
            .combineWith(SettingsStore.settingsVar.signal)
            .map { (ov, settings) =>
              val accounts = settings.inAccountOrder(ov.toList.flatMap(_.accounts)).map(_.account)
              val ids      = accounts.map(_.id)
              accounts.zipWithIndex.map((a, i) => OrderRow(a.id, a.displayName, i, ids))
            }
            .split(_.id) { (_, _, row) =>
              div(
                cls := "order",
                span(child.text <-- row.map(_.name)),
                moveButton(row, "Up", -1),
                moveButton(row, "Down", 1)
              )
            }
      )

    private def poolToggles: HtmlElement =
      div(
        cls := "group",
        h2(cls := "group-title", "Pools"),
        children <-- AppState.overviewVar.signal.map { ov =>
          ov.toList.flatMap(_.accounts).flatMap { aa =>
            aa.pools.map(pa => PoolKey(aa.account.id, pa.pool.id) -> s"${aa.account.displayName}: ${pa.pool.name}")
          }
        }.distinct.map { pools =>
          if (pools.isEmpty) List(p(cls := "note", "No pools yet."))
          else
            pools.map { (key, label) =>
              toggle(label, !_.hidden.contains(key), SettingsStore.setVisible(key, _))
            }
        }
      )

    private def autoRefresh: HtmlElement =
      div(
        cls := "group spaced",
        label(cls := "group-title", forId := "auto-refresh", "Auto-refresh"),
        select(
          cls    := "select",
          idAttr := "auto-refresh",
          value <-- SettingsStore.settingsVar.signal.map(_.refreshMins.toString),
          onChange.mapToValue -->
            { v => AutoRefresh.setIntervalMins(v.toIntOption.getOrElse(UiSettings().refreshMins)) },
          AutoRefresh.Options.map((mins, text) => option(value := mins.toString, text))
        ),
        span(cls := "muted", child.text <-- AutoRefresh.nextText.map(t => s"Next refresh: $t"))
      )

    private def kickControls: Modifier[HtmlElement] =
      child <-- SettingsStore.settingsVar.signal.map { settings =>
        if (!settings.showKick) emptyNode
        else
          div(
            cls := "group spaced",
            h2(cls := "group-title", "Kicks use quota"),
            smallButton("Kick expired", "", Api.kickAll(force = false)),
            smallButton("Force kick all", "warn", Api.kickAll(force = true))
          )
      }

    def apply(): Modifier[HtmlElement] =
      child <-- AppState.panelOpenVar.signal.map { open =>
        if (!open) emptyNode
        else
          asideTag(
            cls        := "panel",
            aria.label := "Customise",
            showToggles,
            accountOrder,
            poolToggles,
            autoRefresh,
            kickControls,
            button(
              cls := "btn fill-block",
              typ := "button",
              "Reset to defaults",
              onClick --> { _ => SettingsStore.reset() }
            )
          )
      }
  }

  object LogsView {

    private def row(entry: LogEntry): HtmlElement =
      div(
        cls := s"log ${entry.level.toLowerCase}",
        span(cls := "log-time", title := Clock.timeOnly(entry.epochMs), Clock.localDate(entry.epochMs)),
        span(cls := "log-level", entry.level),
        span(cls := "log-message", entry.message)
      )

    def apply(pollMs: Int = 5000): HtmlElement =
      mainTag(
        cls := "main",
        EventStream.periodic(pollMs) --> { _ => Api.fetchLogs() },
        div(
          cls := "logs",
          children <-- AppState.logsVar.signal.distinct.map { entries =>
            if (entries.isEmpty) List(p(cls := "note", "No log entries yet."))
            else entries.reverse.map(row(_))
          }
        )
      )
  }

  object ProviderLogo {

    def colour(provider: Provider): String = provider match {
      case Provider.Claude      => "#d97757"
      case Provider.Codex       => "var(--neutral)"
      case Provider.Agy         => "#4285f4"
      case Provider.OpenCode    => "#a78bfa"
      case Provider.CommandCode => "#34d399"
      case Provider.Tarka       => "#e879a6"
    }

    def apply(provider: Provider): HtmlElement =
      span(
        cls                 := "provider-logo",
        role                := "img",
        title               := provider.toString,
        aria.label          := provider.toString,
        styleProp("--logo") := s"url(/$IconDirectory/${provider.iconFile})"
      )
  }
}
