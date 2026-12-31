package net.kurobako.clankers.backend

import cats.effect.IO
import cats.effect.Resource
import fs2.io.file.Files
import java.time.Instant
import java.time.OffsetDateTime
import munit.CatsEffectSuite
import net.kurobako.clankers.shared.*
import upickle.default.*

class TarkaSuite extends CatsEffectSuite {
  import TarkaAgent.*

  private val HourMs = 3600000L

  private def at(text: String): Long = Instant.parse(text).toEpochMilli

  private val joined = "2026-12-10T09:30:00Z"
  private val list   = Rates(input = 0.03, cachedInput = 0.004, output = 0.12)

  private def record(ledger: Option[Ledger], input: Long, output: Long, now: String): Ledger =
    TarkaAgent.record(ledger, Reading(input, input / 2L, output, at(joined), at(now)))

  private def slice(from: String, to: String, input: Long, output: Long): Slice =
    Slice(at(from), at(to), input, input / 2L, output)

  private val reply = """{
    "rates": { "input": 3000000, "cached": 400000, "output": 12000000 },
    "slots": 5,
    "plan": { "active": true, "current": { "currency": "usd", "monthly_minor": 1000 } },
    "seats": [ { "active": 4, "waiting": 1 } ],
    "people": [ { "id": "u", "name": "someone@example.com", "self": true } ],
    "usage": { "days": 30, "fresh": 60, "cached": 940, "output": 7, "covered": 10, "wait_ms": 110000 },
    "receipts": [ { "period_start": "2026-12-10T09:30:00Z", "status": "paid" } ]
  }"""

  test("the billing reply gives the seat, fee, token totals, and start date") {
    val found = read[Workspace](reply)
    assertEquals(found.user, Some("someone@example.com"))
    assertEquals(found.monthlyFeeUSD, Some(10.0))
    assertEquals(found.joinedMs, Some(at(joined)))
    assertEquals((found.usage.fresh, found.usage.cached, found.usage.output), (60L, 940L, 7L))
    assertEquals(found.seatStatus(0L).map(_.summary), Some("4 of 5 active, 1 waiting"))
    assertEquals(found.seatStatus(0L).flatMap(_.averageWaitSeconds), Some(11.0))
    assertEqualsDouble(found.rates.rates.cachedInput, 0.004, 1e-12)
  }

  test("a pasted Cookie header becomes a curl cookie file") {
    assertEquals(
      cookieJar("tarkahq.com", "Cookie: a=1; b=x=y"),
      Some(
        "#HttpOnly_tarkahq.com\tFALSE\t/\tTRUE\t0\ta\t1\n#HttpOnly_tarkahq.com\tFALSE\t/\tTRUE\t0\tb\tx=y\n"
      )
    )
    assertEquals(cookieJar("tarkahq.com", "not a cookie"), None)
    assertEquals(cookieJar("tarkahq.com", "a=1\nevil\t"), None)
  }

  test("a request copied as cURL gives the cookie and the workspace") {
    val id      = "00000000-1111-2222-3333-444444444444"
    val firefox = s"curl 'https://tarkahq.com/api/billing/workspace?days=30' \\  -H 'Accept: */*' " +
      s"\\  -H 'x-tarka-workspace: $id' \\  -H 'Cookie: a=1; b=2'"
    assertEquals(parsePaste(firefox), Some(Pasted("a=1; b=2", Some(id))))
    assertEquals(parsePaste("curl 'https://tarkahq.com/' -b 'a=1'"), Some(Pasted("a=1", None)))
    assertEquals(parsePaste("curl 'https://tarkahq.com/' -H 'Accept: */*'"), None)
    assertEquals(parsePaste("a=1; b=2"), Some(Pasted("a=1; b=2", None)))
  }

  test("the first read covers the time since joining") {
    val ledger = record(None, 1000L, 10L, "2026-12-30T00:00:00Z")
    assertEquals(ledger.slices, Vector(Slice(at(joined), at("2026-12-30T00:00:00Z"), 1000L, 500L, 10L)))
  }

  test("later reads add the increase and merge within an hour after a day") {
    val first  = record(None, 1000L, 10L, "2026-12-30T11:00:00Z")
    val second = record(Some(first), 1500L, 12L, "2026-12-30T11:05:00Z")
    val third  = record(Some(second), 1800L, 15L, "2026-12-30T11:10:00Z")
    assertEquals(
      third.slices.drop(1),
      Vector(Slice(first.readMs, second.readMs, 500L, 250L, 2L), Slice(second.readMs, third.readMs, 300L, 150L, 3L))
    )
    val later = record(Some(third), 1900L, 16L, "2026-12-31T12:00:00Z")
    assertEquals(later.slices.drop(1).head, Slice(first.readMs, third.readMs, 800L, 400L, 5L))
    assertEquals(later.slices.size, 3)
  }

  test("an unchanged total adds no slice") {
    val first  = record(None, 1000L, 10L, "2026-12-30T11:00:00Z")
    val second = record(Some(first), 1000L, 10L, "2026-12-30T12:00:00Z")
    assertEquals(second.slices, first.slices)
    assertEquals(second.readMs, at("2026-12-30T12:00:00Z"))
  }

  test("totals that fall add nothing and become the new baseline") {
    val first  = record(None, 1000L, 10L, "2026-12-30T11:00:00Z")
    val second = record(Some(first), 900L, 9L, "2026-12-30T13:00:00Z")
    val third  = record(Some(second), 1000L, 10L, "2026-12-30T15:00:00Z")
    assertEquals(second.slices, first.slices)
    assertEquals(third.slices.last, Slice(second.readMs, third.readMs, 100L, 50L, 1L))
  }

  test("peak hours are weekday 01:00 to 04:00 and 06:00 to 10:00 UTC") {
    assertEquals(peakFraction(at("2026-12-30T01:00:00Z"), at("2026-12-30T04:00:00Z")), 1.0)
    assertEquals(peakFraction(at("2026-12-30T04:00:00Z"), at("2026-12-30T06:00:00Z")), 0.0)
    assertEquals(peakFraction(at("2026-12-30T09:00:00Z"), at("2026-12-30T11:00:00Z")), 0.5)
    assertEquals(peakFraction(at("2027-01-02T01:00:00Z"), at("2027-01-02T04:00:00Z")), 0.0)
  }

  test("DeepSeek cost doubles in peak hours") {
    val off  = slice("2026-12-30T12:00:00Z", "2026-12-30T13:00:00Z", 2000000L, 1000000L)
    val peak = slice("2026-12-30T07:00:00Z", "2026-12-30T08:00:00Z", 2000000L, 1000000L)
    val base = 0.15 + 0.003 + 0.6
    assertEqualsDouble(spend(Vector(off), 0L, Long.MaxValue, list).deepSeekUSD, base, 1e-9)
    assertEqualsDouble(spend(Vector(peak), 0L, Long.MaxValue, list).deepSeekUSD, base * 2.0, 1e-9)
    assertEqualsDouble(spend(Vector(off), 0L, Long.MaxValue, list).tarkaUSD, 0.154, 1e-9)
  }

  test("the fee share uses the Tarka price") {
    val used  = slice("2026-12-30T12:00:00Z", "2026-12-30T13:00:00Z", 200000000L, 10000000L)
    val total = spend(Vector(used), 0L, Long.MaxValue, list).copy(monthlyFeeUSD = Some(10.0))
    assertEquals(total.feePercent, Some(46.0))
    assertEquals(total.uncachedTokens, 100000000L)
    assertEquals(total.cachedPercent, 50L)
  }

  test("a slice across a renewal is split by time") {
    val cycle = Agent.monthlyPeriod(OffsetDateTime.parse(joined), at("2027-02-01T00:00:00Z"))
    val start = cycle.start.toEpochMilli
    assertEquals(cycle.start, Instant.parse("2027-01-10T09:30:00Z"))
    assertEquals(cycle.end, Instant.parse("2027-02-10T09:30:00Z"))
    val across = Slice(start - HourMs, start + 3L * HourMs, 4000L, 2000L, 400L)
    val inside = spend(Vector(across), start, cycle.end.toEpochMilli, list)
    assertEquals(inside.inputTokens, 3000L)
    assertEquals(inside.outputTokens, 300L)
  }

  test("the member pool has no window and no fee") {
    val now                = at("2026-12-30T00:00:00Z")
    val ledger             = record(None, 1000L, 10L, "2026-12-30T00:00:00Z")
    val List(cycle, since) = pools(ledger, read[Workspace](reply), now): @unchecked
    assertEquals(cycle.windowResetAtEpochMs, at("2027-01-10T09:30:00Z"))
    assertEquals(since.poolName, "since 10 Dec")
    assertEquals(since.spend.flatMap(_.monthlyFeeUSD), None)

    val merged = Store.mergePools(Nil, List(cycle, since), now, "m")
    assertEquals(merged.map(_.remainingFraction), List(None, None))
    assertEquals(merged.map(_.windowStartedAtEpochMs), List(Some(at(joined)), None))
  }

  test("a signed-out account asks for a session cookie and reads nothing") {
    val account = Account("tarka", "Tarka", Provider.Tarka)
    Resource.make(Files[IO].createTempDirectory)(Files[IO].deleteRecursively(_)).use { dir =>
      for {
        status <- TarkaAgent.getAuthStatus(account, dir)
        usage  <- TarkaAgent.discoverUsage(account, dir)
        signIn <- TarkaAgent.startAuth(account, dir, AuthStartRequest(AuthMethod.SessionCookie))
        bad    <- TarkaAgent.submitAuth(account, dir, AuthSubmitRequest(apiKey = Some("nonsense")))
      } yield {
        assertEquals(TarkaAgent.signInMethods(Store.authState(status)), List(AuthMethod.SessionCookie))
        assertEquals(usage, Nil)
        assertEquals(signIn.response.step, AuthStep.PasteSecret)
        assertEquals(bad.success, false)
      }
    }
  }
}
