package net.kurobako.clankers

import munit.FunSuite
import net.kurobako.clankers.shared.*

class WebappSuite extends FunSuite {
  import webapp.Sparkline
  import webapp.Wording

  private val hourMs = 3600000L

  test("Wording.pace: says how far from an even spend the usage is") {
    assertEquals(Wording.pace(0.0), "Even")
    assertEquals(Wording.pace(1.5), "1.5% over")
    assertEquals(Wording.pace(-1.5), "1.5% under")
    assertEquals(Wording.pace(22.0), "22.0% over")
    assertEquals(Wording.pace(-15.0), "15.0% under")
  }

  test("Wording: reset wording and relative age") {
    assertEquals(Wording.resetsIn(hourMs, 0L), "Resets in 1h")
    assertEquals(Wording.resetsIn(hourMs, hourMs), "Window expired")
    assertEquals(Wording.ago(thenMs = 0L, nowMs = 20000L), "just now")
    assertEquals(Wording.ago(thenMs = 0L, nowMs = 60000L), "1 minute ago")
    assertEquals(Wording.ago(thenMs = 0L, nowMs = 4L * 60000L), "4 minutes ago")
    assertEquals(Wording.ago(thenMs = 0L, nowMs = 2L * hourMs), "2 hours ago")
  }

  test("Api.clearOverviewError: clears the overview error but keeps other notices") {
    webapp.AppState.messageVar.set(Some("Error loading overview: TypeError: Failed to fetch"))
    webapp.Api.clearOverviewError()
    assertEquals(webapp.AppState.messageVar.now(), None)
    webapp.AppState.messageVar.set(Some("Kicked opencode-primary"))
    webapp.Api.clearOverviewError()
    assertEquals(webapp.AppState.messageVar.now(), Some("Kicked opencode-primary"))
    webapp.AppState.messageVar.set(None)
  }

  test("Api.replaceAccount: swaps in the synced account and keeps the rest in order") {
    def row(id: String, loggedIn: Boolean) = AccountAccounting(
      account = Account(id = id, displayName = id, provider = Provider.Claude),
      windowStatus = WindowStatus(
        isActive = false,
        windowStartedAtEpochMs = None,
        windowResetAtEpochMs = None,
        remainingMinutes = 0L,
        elapsedPercent = 0.0,
        needsKick = false
      ),
      authState = AuthState(loggedIn, None, None, None),
      lastKickResult = None
    )
    val overview = UnifiedOverview(
      totalAccounts = 3,
      activeWindows = 0,
      accountsNeedingKick = 0,
      accounts = List("a", "b", "c").map(row(_, loggedIn = false)),
      uptimeSeconds = 0L,
      schedulerActive = true,
      schedulerCheckIntervalSeconds = 30L
    )
    val replaced = webapp.Api.replaceAccount(overview, row("b", loggedIn = true))
    assertEquals(
      replaced.accounts.map(aa => aa.account.id -> aa.authState.loggedIn),
      List("a" -> false, "b" -> true, "c" -> false)
    )
  }

  test("Sparkline.Trend: connects known points, starts at the first reading, and ends level with elapsed time") {
    val trend  = Sparkline.Trend()
    val used   = List.tabulate(24)(i => Option.when(i == 3 || i == 9 || i == 12)(i * 2.0))
    val points = trend.points(used, 52.0)
    assertEquals(points.size, 3)
    assertEqualsDouble(points.head.x, 3.5 / 24 * trend.width, delta = 1e-9)
    assertEqualsDouble(points(1).x, 9.5 / 24 * trend.width, delta = 1e-9)
    assertEqualsDouble(points.last.x, 0.52 * trend.width, delta = 1e-9)
    assertEqualsDouble(points.last.y, trend.y(24.0), delta = 1e-9)
    assertEquals(trend.points(List.fill(24)(None), 50.0), Nil)
  }

  test("Sparkline.Trend: zero sits at the bottom edge, 100 at the top, and out of range values are clamped") {
    val trend = Sparkline.Trend()
    assertEqualsDouble(trend.y(0.0), trend.height - 1.0, delta = 1e-9)
    assertEqualsDouble(trend.y(100.0), 1.0, delta = 1e-9)
    assertEquals(trend.y(250.0), trend.y(100.0))
    val full = List.fill(24)(Some(50.0))
    assertEqualsDouble(trend.points(full, 100.0).last.x, trend.width, delta = 1e-9)
  }

  test("Sparkline.Rate: breaks the line at gaps, caps at the top and keeps lone readings") {
    val rate = Sparkline.Rate()
    val pace = List.tabulate(24) {
      case 0 | 1 => Some(1.0)
      case 2     => None
      case 3     => Some(7.0)
      case 4     => None
      case 5 | 6 => Some(0.0)
      case _     => None
    }
    val runs = rate.runs(pace)
    assertEquals(runs.map(_.size), List(2, 1, 2))
    assertEqualsDouble(runs.head.head.y, rate.y(rate.steady), delta = 1e-9)
    assertEqualsDouble(runs(1).head.y, 1.0, delta = 1e-9)
    assertEqualsDouble(runs(2).head.y, rate.height - 1.0, delta = 1e-9)
    assertEquals(rate.runs(List.fill(24)(None)), Nil)
  }

  test("Sparkline.Rate: the steady rate guide matches the mock position") {
    assertEqualsDouble(Sparkline.Rate().y(1.0), 27.0 - 26.0 / 3.0, delta = 1e-9)
  }

  test("Sparkline.pointsAttr: formats to one decimal and doubles a lone point so it draws") {
    assertEquals(
      Sparkline.pointsAttr(List(Sparkline.Point(0.0, 35.0), Sparkline.Point(12.25, 1.04))),
      "0.0,35.0 12.3,1.0"
    )
    assertEquals(Sparkline.pointsAttr(List(Sparkline.Point(5.0, 6.0))), "5.0,6.0 5.0,6.0")
    assertEquals(Sparkline.pointsAttr(Nil), "")
  }
}
