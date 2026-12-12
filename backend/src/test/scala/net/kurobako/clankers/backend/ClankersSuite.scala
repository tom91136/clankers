package net.kurobako.clankers.backend

import cats.effect.IO
import cats.syntax.all.*
import fs2.io.file.Files
import fs2.io.file.PosixPermissions
import java.time.Instant
import munit.CatsEffectSuite
import net.kurobako.clankers.shared.*
import scala.concurrent.duration.*
import upickle.default.*

class ClankersSuite extends CatsEffectSuite {
  import Agent.*
  import Store.UsagePace

  test("Models round-trip JSON serialization with uPickle") {
    val account = Account(
      id = "test-claude",
      displayName = "Test Claude Account",
      provider = Provider.Claude,
      kickModel = Some("haiku")
    )
    val json    = write(account)
    val decoded = read[Account](json)
    assertEquals(decoded.id, account.id)
    assertEquals(decoded.displayName, account.displayName)
    assertEquals(decoded.provider, Provider.Claude)
    assertEquals(decoded.kickModel, Some("haiku"))
  }

  test("Provider enum deserialization is case-insensitive") {
    assertEquals(read[Provider]("\"claude\""), Provider.Claude)
    assertEquals(read[Provider]("\"Claude\""), Provider.Claude)
    assertEquals(read[Provider]("\"codex\""), Provider.Codex)
    assertEquals(read[Provider]("\"Codex\""), Provider.Codex)
    assertEquals(read[Provider]("\"agy\""), Provider.Agy)
    assertEquals(read[Provider]("\"Agy\""), Provider.Agy)
    assertEquals(read[Provider]("\"commandcode\""), Provider.CommandCode)
    assertEquals(read[Provider]("\"CommandCode\""), Provider.CommandCode)
  }

  test("AuthMethod enum deserialization is case-insensitive and snake_case tolerant") {
    assertEquals(read[AuthMethod]("\"DeviceCode\""), AuthMethod.DeviceCode)
    assertEquals(read[AuthMethod]("\"device_code\""), AuthMethod.DeviceCode)
    assertEquals(read[AuthMethod]("\"token_injection\""), AuthMethod.TokenInjection)
    assertEquals(read[AuthMethod]("\"api_key\""), AuthMethod.ApiKey)
    assertEquals(read[AuthMethod]("\"interactive\""), AuthMethod.Interactive)
  }

  test("All API models can serialize and deserialize") {
    val createReq = CreateAccountRequest(
      id = "acc-1",
      displayName = "Codex Dev",
      provider = Provider.Codex,
      kickModel = Some("gpt-reserve")
    )
    val createJson = write(createReq)
    val parsedReq  = read[CreateAccountRequest](createJson)
    assertEquals(parsedReq.id, "acc-1")
    assertEquals(parsedReq.provider, Provider.Codex)

    val winStatus = WindowStatus(
      isActive = true,
      windowStartedAtEpochMs = Some(1000L),
      windowResetAtEpochMs = Some(5000L),
      remainingMinutes = 4L,
      elapsedPercent = 25.0,
      needsKick = false
    )
    val winJson   = write(winStatus)
    val parsedWin = read[WindowStatus](winJson)
    assertEquals(parsedWin.isActive, true)
    assertEquals(parsedWin.remainingMinutes, 4L)

    val err = ApiError("CONFLICT", "Already exists")
    assertEquals(read[ApiError](write(err)), err)

    val msg = ApiMessage("Successfully authorized", success = true)
    assertEquals(read[ApiMessage](write(msg)), msg)
  }

  test("Store: account lifecycle (create, get, update, delete)") {
    for {
      tempDir      <- Files[IO].createTempDirectory
      store        <- Store.init(tempDir, System.currentTimeMillis(), agents = FakeAgent.forProvider(_))
      initAccounts <- store.listAccounts
      _ = assertEquals(initAccounts.map(_.provider).toSet, Provider.values.toSet)

      createRes <- store.createAccount(
        CreateAccountRequest(
          id = "custom-agy",
          displayName = "Custom Antigravity",
          provider = Provider.Agy,
          kickModel = Some("gemini-3.8-flash-low")
        )
      )
      createdAcc = createRes.toOption.get
      _          = assertEquals(createdAcc.id, "custom-agy")

      conflictRes <- store.createAccount(
        CreateAccountRequest(
          id = "custom-agy",
          displayName = "Custom Duplicate",
          provider = Provider.Agy
        )
      )
      _ = assert(conflictRes.isLeft)

      fetched <- store.getAccount("custom-agy")
      _ = assertEquals(fetched.map(_.displayName), Some("Custom Antigravity"))

      updateRes <- store.updateAccount(
        "custom-agy",
        UpdateAccountRequest(displayName = Some("Custom Antigravity Renamed"))
      )
      _ = assertEquals(updateRes.toOption.map(_.displayName), Some("Custom Antigravity Renamed"))

      deleteRes <- store.deleteAccount("custom-agy")
      _ = assertEquals(deleteRes, Right(()))

      afterDelete <- store.getAccount("custom-agy")
      _ = assertEquals(afterDelete, None)
      _ <- Files[IO].deleteRecursively(tempDir)
    } yield ()
  }

  test("Store: window status calculation") {
    for {
      tempDir <- Files[IO].createTempDirectory
      store   <- Store.init(tempDir, System.currentTimeMillis(), agents = FakeAgent.forProvider(_))
      acc = Account(
        id = "test-window",
        displayName = "Window Test",
        provider = Provider.Claude,
        autoKickEnabled = true
      )
      windowed = (start: Long, reset: Long) =>
        acc.copy(pools =
          List(QuotaPool("session", "s", "m", windowStartedAtEpochMs = Some(start), windowResetAtEpochMs = Some(reset)))
        )

      status1 = store.computeWindowStatus(acc, System.currentTimeMillis())
      _       = assertEquals(status1.isActive, false)
      _       = assertEquals(status1.needsKick, true)

      now       = System.currentTimeMillis()
      activeAcc = windowed(now - 60000L, now + 120000L)
      status2   = store.computeWindowStatus(activeAcc, now)
      _         = assertEquals(status2.isActive, true)
      _         = assertEquals(status2.needsKick, false)
      _         = assert(status2.remainingMinutes >= 1L)

      expiredAcc = windowed(now - 600000L, now - 1000L)
      status3    = store.computeWindowStatus(expiredAcc, now)
      _          = assertEquals(status3.isActive, false)
      _          = assertEquals(status3.needsKick, true)

      disabledKickAcc = expiredAcc.copy(autoKickEnabled = false)
      status4         = store.computeWindowStatus(disabledKickAcc, now)
      _               = assertEquals(status4.needsKick, false)
      _ <- Files[IO].deleteRecursively(tempDir)
    } yield ()
  }

  test("Store: profile directory isolation") {
    for {
      tempDir <- Files[IO].createTempDirectory
      store   <- Store.init(tempDir, System.currentTimeMillis(), agents = FakeAgent.forProvider(_))
      acc1 = Account(id = "user1-claude", displayName = "User 1", provider = Provider.Claude)
      acc2 = Account(id = "user2-claude", displayName = "User 2", provider = Provider.Claude)
      p1   = store.getProfileDir(acc1)
      p2   = store.getProfileDir(acc2)
      _    = assertNotEquals(p1, p2)
      _    = assertEquals(p1.fileName.toString, "user1-claude")
      _    = assertEquals(p2.fileName.toString, "user2-claude")
      _ <- Files[IO].deleteRecursively(tempDir)
    } yield ()
  }

  test("Store: a successful kick starts the pool's window and keeps its token usage") {
    for {
      tempDir <- Files[IO].createTempDirectory
      store   <- Store.init(tempDir, System.currentTimeMillis(), agents = FakeAgent.forProvider(_))
      usage   = TokenUsage(inputTokens = 1500L, outputTokens = 250L, totalTokens = 1750L, costUSD = Some(0.005))
      kickRes = KickResult(
        responseSnippet = "Hello! How can I assist you?",
        durationMs = 1200L,
        tokenUsage = Some(usage),
        error = None
      )
      updatedOpt <- store.recordKickResult("claude-primary", kickRes, "haiku")
      updated = updatedOpt.get
      _       = assert(updated.pools.head.windowStartedAtEpochMs.isDefined)
      _       = assert(updated.pools.head.windowResetAtEpochMs.isDefined)
      state <- store.getAccountAccounting(updated)
      _ = assertEquals(state.lastKickResult.flatMap(_.tokenUsage), Some(usage))
      _ <- Files[IO].deleteRecursively(tempDir)
    } yield ()
  }

  test("Agents configuration and default dumb models") {
    assertEquals(ClaudeAgent.defaultModel, "haiku")
    assertEquals(CodexAgent.defaultModel, "gpt-reserve")
    assertEquals(AgyAgent.defaultModel, "")
    assertEquals(CommandCodeAgent.defaultModel, "deepseek/deepseek-v4.1-flash")

    assertEquals(Store.agentFor(Provider.Claude).binaryName, "claude")
    assertEquals(Store.agentFor(Provider.Codex).binaryName, "codex")
    assertEquals(Store.agentFor(Provider.Agy).binaryName, "agy")
    assertEquals(Store.agentFor(Provider.CommandCode).binaryName, "command-code")
    assertEquals(Provider.values.toList.map(Store.agentFor(_).provider), Provider.values.toList)
  }

  test("ProcessRunner: closes stdin when stdin is empty so stdin-reading processes don't hang") {
    ProcessRunner.run(ProcessRunner.Command("cat", Nil), stdin = "", timeout = 3.seconds).map { res =>
      assertEquals(res.exitCode, 0)
      assertEquals(res.stdout, "")
    }
  }

  test("ProcessRunner: feeds non-empty stdin properly") {
    ProcessRunner.run(ProcessRunner.Command("cat", Nil), stdin = "hello clankers\n", timeout = 3.seconds).map { res =>
      assertEquals(res.exitCode, 0)
      assertEquals(res.stdout, "hello clankers\n")
    }
  }

  test("CodexAgent: executeKick closes stdin and reads the reply from the CLI") {
    val acc = Account(id = "codex-test", displayName = "Codex Test", provider = Provider.Codex)
    for {
      dir <- Files[IO].createTempDirectory
      script = dir / "codex"
      reply  = """{"type":"item.completed","item":{"text":"hello"}}"""
      _ <- fs2.Stream.emit(
        s"#!/bin/sh\ncat >/dev/null\necho '$reply'\n"
      ).through(Files[IO].writeUtf8(script)).compile.drain
      _ <- Files[IO].setPosixPermissions(script, PosixPermissions.fromOctal("700").get)
      agent = FakeAgent.CodexAt(Some(script))
      res <- agent.executeKick(acc, dir, "hi", "fake-model")
      _   <- Files[IO].deleteRecursively(dir)
    } yield {
      assertEquals(res.error, None)
      assertEquals(res.responseSnippet, "hello")
    }
  }

  test("CommandCodeAgent: executeKick reads the final result frame") {
    val acc = Account(id = "commandcode-test", displayName = "Command Code Test", provider = Provider.CommandCode)
    for {
      dir <- Files[IO].createTempDirectory
      script = dir / "command-code"
      reply  =
        """{"type":"result","subtype":"success","usage":{"inputTokens":10,"outputTokens":5},"finalText":"hello"}"""
      _ <- fs2.Stream
        .emit(s"#!/bin/sh\ncat >/dev/null\necho '$reply'\n")
        .through(Files[IO].writeUtf8(script))
        .compile
        .drain
      _ <- Files[IO].setPosixPermissions(script, PosixPermissions.fromOctal("700").get)
      agent = FakeAgent.CommandCodeAt(Some(script))
      res <- agent.executeKick(acc, dir, "hi", "fake-model")
      _   <- Files[IO].deleteRecursively(dir)
    } yield {
      assertEquals(res.error, None)
      assertEquals(res.responseSnippet, "hello")
      assertEquals(res.tokenUsage.map(_.totalTokens), Some(15L))
    }
  }

  private val hourMs = 3600000L

  private def discovered(
      id: String,
      resetMs: Long,
      remaining: Double,
      windowMinutes: Long = 300L
  ): PoolUsage =
    PoolUsage(id, id, resetMs, remaining, windowMinutes)

  test("Store.mergePools: a full pool whose reset moves with the clock has no started window") {
    val now    = 1000L * hourMs
    val merged = Store.mergePools(Nil, List(discovered("argon", now + 168L * hourMs, 1.0, 10080L)), now, "m")
    assertEquals(merged.map(_.windowResetAtEpochMs), List(None))
    assertEquals(merged.map(_.windowStartedAtEpochMs), List(None))
  }

  test("Store.mergePools: a full pool with a fixed earlier reset has a started window") {
    val now    = 1000L * hourMs
    val merged = Store.mergePools(Nil, List(discovered("session", now + 3L * hourMs, 1.0)), now, "m")
    assertEquals(merged.map(_.windowResetAtEpochMs), List(Some(now + 3L * hourMs)))
    assertEquals(merged.map(_.windowStartedAtEpochMs), List(Some(now - 2L * hourMs)))
  }

  test("Store.mergePools: a read straight after a kick keeps the kicked window") {
    val now  = 1000L * hourMs
    val pool = QuotaPool(
      id = "session",
      name = "s",
      model = "m",
      windowStartedAtEpochMs = Some(now - 1000L),
      windowResetAtEpochMs = Some(now + 5L * hourMs - 1000L),
      lastKickedAtEpochMs = Some(now - 1000L)
    )
    val merged = Store.mergePools(List(pool), List(discovered("session", now + 5L * hourMs, 1.0)), now, "m")
    assertEquals(merged.map(_.windowResetAtEpochMs), List(pool.windowResetAtEpochMs))
  }

  test("Store.mergePools: an unreported pool goes while its window should run, and stays once idle") {
    val now      = 1000L * hourMs
    val reported = List(discovered("week", now + 24L * hourMs, 0.5, 10080L))
    val running  = QuotaPool(id = "default", name = "d", model = "m", windowResetAtEpochMs = Some(now + hourMs))
    val idle     = running.copy(windowResetAtEpochMs = Some(now - hourMs))
    val weekly   = QuotaPool(id = "fable", name = "f", model = "m", autoKickEnabled = false)
    assertEquals(Store.mergePools(List(running, weekly), reported, now, "m").map(_.id), List("week"))
    assertEquals(Store.mergePools(List(idle), reported, now, "m").map(_.id), List("default", "week"))
  }

  test("UsagePace.series: spending evenly across the window reads as 1.0 in every slice it covers") {
    val reset   = 24L * hourMs
    val samples = (0L to 12L).map(h => UsagePace.Sample(h * hourMs, h * 100.0 / 24.0, reset)).toList
    val series  = UsagePace().series(samples, 0L, reset)
    assertEquals(series.size, UsagePace().buckets)
    series.take(12).flatten.foreach(pace => assertEqualsDouble(pace, 1.0, delta = 1e-9))
    assertEquals(series.drop(12).flatten, Nil)
  }

  test("UsagePace.series: an idle stretch reads as zero, a gap has no value, and a new window does not count") {
    val reset  = 24L * hourMs
    val series = UsagePace().series(
      List(
        UsagePace.Sample(0L, 10.0, reset),
        UsagePace.Sample(hourMs, 10.0, reset),
        UsagePace.Sample(20L * hourMs, 90.0, reset),
        UsagePace.Sample(21L * hourMs, 5.0, reset + 24L * hourMs)
      ),
      0L,
      reset
    )
    assertEquals(series.head, Some(0.0))
    assert(series(10).exists(_ > 1.0))
    assertEquals(series(21), None)
  }

  test("UsagePace.usedSeries: keeps the latest read per slice, and ignores other windows and empty slices") {
    val reset  = 24L * hourMs
    val series = UsagePace().usedSeries(
      List(
        UsagePace.Sample(hourMs, 10.0, reset),
        UsagePace.Sample(hourMs + 60000L, 12.0, reset),
        UsagePace.Sample(5L * hourMs, 30.0, reset),
        UsagePace.Sample(6L * hourMs, 99.0, reset + 24L * hourMs)
      ),
      0L,
      reset
    )
    assertEquals(series.size, UsagePace().buckets)
    assertEquals(series(1), Some(12.0))
    assertEquals(series(5), Some(30.0))
    assertEquals(series(6), None)
  }

  private val codexAccount = Account("codex-primary", "Codex", Provider.Codex)

  private def codexLimit(id: String, secondary: String) =
    s"""{"limitId":"$id","limitName":null,"primary":{"usedPercent":61,"windowDurationMins":300,"resetsAt":1795706800},
       |"secondary":$secondary}""".stripMargin

  test("Store.init: a corrupt accounts file stops startup and stays as it was") {
    for {
      dir <- Files[IO].createTempDirectory
      file = dir / "accounts.json"
      _       <- fs2.Stream.emit("[{not json").through(Files[IO].writeUtf8(file)).compile.drain
      result  <- Store.init(dir, 0L, agents = FakeAgent.forProvider(_)).attempt
      content <- Files[IO].readUtf8(file).compile.string
    } yield {
      assert(result.left.exists(_.getMessage.contains("accounts.json is corrupt")), result)
      assertEquals(content, "[{not json")
    }
  }

  test("Store.usageFailing: a failing read keeps its first time until it is cleared") {
    val first = Store.usageFailing(Map.empty, "a", 10L)
    assertEquals(Store.usageFailing(first, "a", 20L), Map("a" -> 10L))
  }

  test("Format.usageUnread: says how long reads have been failing") {
    assert(Format.usageUnread(sinceMs = 0L, nowMs = 720000L).startsWith("Couldn't read usage for 12m."))
  }

  test("CodexAgent.parseRateLimits: the main limit's primary window is the kickable default pool") {
    val weekly = """{"usedPercent":20.5,"windowDurationMins":10080,"resetsAt":null}"""
    val reply  = s"""{"id":1,"result":{"rateLimitsByLimitId":{"codex":${codexLimit("codex", weekly)}}}}"""
    val pools  = CodexAgent.parseRateLimits(reply, codexAccount, 1000L)
    assertEquals(
      pools.map(p => (p.poolId, p.poolName, p.autoKickEnabled)),
      List(("default", "Codex 5hr limit", true), ("codex-secondary", "Codex 1wk limit", false))
    )
    assertEquals(pools.map(_.windowResetAtEpochMs), List(1795706800000L, 1000L + 10080L * 60000L))
    assertEqualsDouble(pools.head.remainingFraction, 0.39, delta = 1e-9)
  }

  test("CodexAgent.parseRateLimits: other limits are tracked but not kicked") {
    val reply = s"""{"id":1,"result":{"rateLimitsByLimitId":{"spark":${codexLimit("spark", "null")}}}}"""
    val pools = CodexAgent.parseRateLimits(reply, codexAccount, 0L)
    assertEquals(pools.map(p => (p.poolId, p.autoKickEnabled)), List(("spark-primary", false)))
  }

  test("CodexAgent.parseRateLimits: an error reply has no pools") {
    assertEquals(CodexAgent.parseRateLimits("""{"id":1,"error":{"message":"no"}}""", codexAccount, 0L), Nil)
  }

  test("ClaudeAgent.parseUsageOutput: parses all session and multi-pool weekly limits (all models + fable)") {
    val sampleUsage =
      """You are currently using your subscription to power your Claude Code usage
        |
        |Current session: 4% used · resets Oct 28, 4:59pm (Europe/London)
        |Current week (all models): 18% used · resets Nov 3, 3:59pm (Europe/London)
        |Current week (Fable): 0% used · resets Nov 3, 4pm (Europe/London)
        |""".stripMargin

    val account = Account(
      id = "claude-test",
      displayName = "Claude Test",
      provider = Provider.Claude
    )

    val pools = ClaudeAgent.parseUsageOutput(sampleUsage, account, System.currentTimeMillis())
    assertEquals(pools.size, 3)

    val session = pools.find(_.poolId == "default").get
    assertEquals(session.poolName, "Claude 5hr limit")
    assertEquals(session.windowMinutes, 300L)
    assertEquals(session.autoKickEnabled, true)
    assertEquals(session.remainingFraction, 0.96)
    assert(session.windowResetAtEpochMs > 0L)

    val weeklyAll = pools.find(_.poolId == "claude-weekly").get
    assertEquals(weeklyAll.poolName, "All models 1wk limit")
    assertEquals(weeklyAll.windowMinutes, 10080L)
    assertEquals(weeklyAll.autoKickEnabled, false)
    assertEquals(weeklyAll.remainingFraction, 0.82)
    assert(weeklyAll.windowResetAtEpochMs > 0L)

    val weeklyFable = pools.find(_.poolId == "claude-weekly-fable").get
    assertEquals(weeklyFable.poolName, "Fable 1wk limit")
    assertEquals(weeklyFable.windowMinutes, 10080L)
    assertEquals(weeklyFable.autoKickEnabled, false)
    assertEquals(weeklyFable.remainingFraction, 1.0)
    assert(weeklyFable.windowResetAtEpochMs > 0L)
  }

  test("ClaudeAgent.parseUsageOutput: reads limits that report elapsed time before the reset") {
    val sampleUsage =
      """Current session: 0% used · 1h 22m of 5h · resets Dec 12, 3:40am (Europe/London)
        |Current week (all models): 33% used · day 5 of 7 · resets Dec 14, 8am (Europe/London)
        |Current week (Fable): 0% used · resets Dec 14, 8am (Europe/London)
        |""".stripMargin

    val account = Account(id = "claude-test", displayName = "Claude Test", provider = Provider.Claude)
    val now     = Instant.parse("2026-12-12T00:02:00Z").toEpochMilli
    val pools   = ClaudeAgent.parseUsageOutput(sampleUsage, account, now)

    assertEquals(
      pools.map(p => (p.poolId, p.remainingFraction, Instant.ofEpochMilli(p.windowResetAtEpochMs).toString)),
      List(
        ("default", 1.0, "2026-12-12T03:40:00Z"),
        ("claude-weekly", 0.67, "2026-12-14T08:00:00Z"),
        ("claude-weekly-fable", 1.0, "2026-12-14T08:00:00Z")
      )
    )
    assertEquals(pools.filter(_.notStarted(now)), Nil)
  }

  test("ProcessRunner.httpGet: concurrent requests do not wait on each other") {
    Files[IO].tempFile.use { file =>
      val requests = List.fill(8)(ProcessRunner.httpGet(s"file://$file", List("X-Test: 1")))
      fs2.Stream.emit("ok").through(Files[IO].writeUtf8(file)).compile.drain >>
        requests.parSequence.timeout(10.seconds).map(assertEquals(_, List.fill(8)("ok")))
    }
  }

  test("CommandCodeAgent.parseUsage: 5-hour is kickable, weekly is a budget, monthly follows the billing period") {
    val now     = 1000L * hourMs
    val credits = ujson.Obj(
      "credits" -> ujson.Obj(
        "monthlyCredits"   -> 40,
        "purchasedCredits" -> 10,
        "freeCredits"      -> 0
      ),
      "windowLimits" -> ujson.Obj(
        "limited"  -> true,
        "fiveHour" -> ujson.Obj("used" -> 30, "cap" -> 100, "resetAt" -> (now + 2L * hourMs)),
        "weekly"   -> ujson.Obj("used" -> 40, "cap" -> 200, "resetAt" -> (now + 24L * hourMs))
      )
    )
    val subscription = ujson.Obj(
      "data" -> ujson.Obj(
        "currentPeriodStart" -> (now - 10L * 24L * hourMs),
        "currentPeriodEnd"   -> (now + 20L * 24L * hourMs)
      )
    )
    val summary = ujson.Obj("totalCost" -> 50)
    val account = Account("commandcode-test", "Command Code", Provider.CommandCode)
    val pools   = CommandCodeAgent.parseUsage(Some(credits), Some(subscription), Some(summary), account, now)
    assertEquals(
      pools.map(p => (p.poolId, p.windowMinutes, p.autoKickEnabled)),
      List(("default", 300L, true), ("weekly", 10080L, false), ("monthly", 43200L, false))
    )
    assertEquals(pools(0).remainingFraction, 0.7)
    assertEquals(pools(1).remainingFraction, 0.8)
    assertEquals(pools(2).remainingFraction, 0.5)
    assertEquals(pools(2).windowResetAtEpochMs, now + 20L * 24L * hourMs)
  }

  test("CommandCodeAgent.parseUsage: a window without a reset is reported as not started") {
    val now     = 1000L * hourMs
    val credits = ujson.Obj("windowLimits" -> ujson.Obj("fiveHour" -> ujson.Obj("used" -> 0, "cap" -> 100)))
    val pools   =
      CommandCodeAgent.parseUsage(Some(credits), None, None, Account("c", "C", Provider.CommandCode), now)
    assertEquals(pools.map(_.poolId), List("default"))
    assert(pools.head.notStarted(now))
  }

  test("AccountingApi registers all endpoints and generates OpenAPI with DTO schemas") {
    for {
      tempDir     <- Files[IO].createTempDirectory
      store       <- Store.init(tempDir, System.currentTimeMillis(), agents = FakeAgent.forProvider(_))
      kickService <- KickService.create(store)
      api = AccountingApi(store, kickService, LogBuffer())
      _   = assert(api.allEndpoints.nonEmpty)
      _   = assert(api.allEndpoints.exists(_.info.tags.contains("System")))
      _   = assert(api.allEndpoints.exists(_.info.tags.contains("Accounting")))
      _   = assert(api.allEndpoints.exists(_.info.tags.contains("Accounts")))
      _   = assert(api.allEndpoints.exists(_.info.tags.contains("Authentication")))
      _   = assert(api.allEndpoints.exists(_.info.tags.contains("Kick Service")))
      _   = assert(api.allEndpoints.exists(_.info.tags.contains("Documentation")))

      openApiDoc = ujson.read(api.openApiJson)
      _          = assertEquals(openApiDoc.obj("openapi").str, "3.0.3")
      _          = assert(openApiDoc.obj("paths").obj.contains("/api/health"))
      _          = assert(openApiDoc.obj("paths").obj.contains("/api/overview"))
      _          = assert(openApiDoc.obj("paths").obj.contains("/api/accounts"))
      _          = assert(openApiDoc.obj("paths").obj.contains("/api/accounts/{id}"))
      schemas    = openApiDoc.obj("components").obj("schemas").obj
      _          = assert(schemas.contains("SystemHealthResponse"))
      _          = assert(schemas.contains("UnifiedOverview"))
      _          = assert(schemas.contains("AccountAccounting"))
      _          = assert(schemas.contains("KickResponse"))
      _          = assert(schemas.contains("Account"))
      _          = assert(api.openApiJson.contains("\"$ref\": \"#/components/schemas/SystemHealthResponse\""))
      _ <- Files[IO].deleteRecursively(tempDir)
    } yield ()
  }

  test("UnifiedOverview aggregates account states and metrics correctly") {
    for {
      tempDir  <- Files[IO].createTempDirectory
      store    <- Store.init(tempDir, System.currentTimeMillis(), agents = FakeAgent.forProvider(_))
      overview <- store.getUnifiedOverview(schedulerActive = true, checkIntervalSecs = 60L)
      _ = assertEquals(overview.totalAccounts, Provider.values.length)
      _ = assertEquals(overview.activeWindows, 0)
      _ = assertEquals(overview.accountsNeedingKick, Provider.values.length)
      _ = assertEquals(overview.schedulerActive, true)
      _ = assertEquals(overview.schedulerCheckIntervalSeconds, 60L)
      _ <- Files[IO].deleteRecursively(tempDir)
    } yield ()
  }

  test("Agents unauthenticated auth flows and isolated config paths") {
    for {
      tempDir <- Files[IO].createTempDirectory
      pDir = tempDir / "isolated-profile"
      _ <- Files[IO].createDirectories(pDir)

      claudeAcc = Account(id = "test-claude", displayName = "Claude", provider = Provider.Claude)
      claudeStart <- ClaudeAgent.startAuth(claudeAcc, pDir, AuthStartRequest(method = AuthMethod.ApiKey))
      _ = assertEquals(claudeStart.response.step, AuthStep.PasteSecret)
      _ = assertEquals(claudeStart.response.provider, Provider.Claude)

      claudeSubmit <- ClaudeAgent.submitAuth(
        claudeAcc,
        pDir,
        AuthSubmitRequest(token = Some("sk-ant-test-session-token"))
      )
      _ = assert(claudeSubmit.success)
      claudeCredsExists <- Files[IO].exists(pDir / ".claude" / ".credentials.json")
      _ = assert(claudeCredsExists)

      codexAcc = Account(id = "test-codex", displayName = "Codex", provider = Provider.Codex)
      codexStart <- FakeAgent.CodexAt(None)
        .startAuth(codexAcc, pDir, AuthStartRequest(method = AuthMethod.DeviceCode))
      _ = assertEquals(codexStart.response.step, AuthStep.Failed)
      _ = assertEquals(codexStart.response.provider, Provider.Codex)

      agyAcc = Account(id = "test-agy", displayName = "Agy", provider = Provider.Agy)
      agyStart <- AgyAgent.startAuth(agyAcc, pDir, AuthStartRequest(method = AuthMethod.ApiKey))
      _ = assertEquals(agyStart.response.step, AuthStep.PasteSecret)
      _ = assertEquals(agyStart.response.provider, Provider.Agy)

      agySubmit <- AgyAgent.submitAuth(
        agyAcc,
        pDir,
        AuthSubmitRequest(apiKey = Some("gemini-test-api-key"))
      )
      _ = assert(agySubmit.success)
      agyKeyExists <- Files[IO].exists(pDir / ".gemini" / "antigravity-cli" / "api_key.txt")
      _ = assert(agyKeyExists)
      _ <- Files[IO].deleteRecursively(tempDir)
    } yield ()
  }

  test("KickService: configuration update and status inspection") {
    for {
      tempDir     <- Files[IO].createTempDirectory
      store       <- Store.init(tempDir, System.currentTimeMillis(), agents = FakeAgent.forProvider(_))
      kickService <- KickService.create(store)
      initStatus  <- kickService.getStatus
      _ = assertEquals(initStatus.running, true)
      _ = assertEquals(initStatus.checkIntervalSeconds, 30L)

      newStatus <- kickService.updateConfig(KickSchedulerConfig(enabled = false, checkIntervalSeconds = 120L))
      _ = assertEquals(newStatus.running, false)
      _ = assertEquals(newStatus.checkIntervalSeconds, 120L)
      _ <- Files[IO].deleteRecursively(tempDir)
    } yield ()
  }

  test("Antigravity multi-pool tracking and partial-kick needsKick detection") {
    for {
      tempDir <- Files[IO].createTempDirectory
      store   <- Store.init(tempDir, System.currentTimeMillis(), agents = FakeAgent.forProvider(_))
      agyAcc = Account(
        id = "test-multi-agy",
        displayName = "Multi Pool Agy",
        provider = Provider.Agy,
        autoKickEnabled = true
      )
      pools = AgyAgent.pools(agyAcc)
      _     = assertEquals(pools.map(_.id), List("gemini", "claude"))

      status1 = store.computeWindowStatus(agyAcc, System.currentTimeMillis())
      _       = assertEquals(status1.needsKick, true)

      now              = System.currentTimeMillis()
      geminiActivePool = pools.find(_.id == "gemini").get.copy(
        windowStartedAtEpochMs = Some(now - 10000L),
        windowResetAtEpochMs = Some(now + 18000000L)
      )
      partiallyKickedAcc = agyAcc.copy(pools = List(geminiActivePool, pools.find(_.id == "claude").get))
      status2            = store.computeWindowStatus(partiallyKickedAcc, now)
      _                  = assertEquals(status2.needsKick, true)

      claudeActivePool = pools.find(_.id == "claude").get.copy(
        windowStartedAtEpochMs = Some(now - 10000L),
        windowResetAtEpochMs = Some(now + 18000000L)
      )
      allActiveAcc = agyAcc.copy(pools = List(geminiActivePool, claudeActivePool))
      status3      = store.computeWindowStatus(allActiveAcc, now)
      _            = assertEquals(status3.isActive, true)
      _            = assertEquals(status3.needsKick, false)
      _ <- Files[IO].deleteRecursively(tempDir)
    } yield ()
  }

  test("KickService safety check: does not kick when window is active unless forced") {
    for {
      tempDir     <- Files[IO].createTempDirectory
      store       <- Store.init(tempDir, System.currentTimeMillis(), agents = FakeAgent.forProvider(_))
      kickService <- KickService.create(store)
      _           <- store.recordKickResult(
        "claude-primary",
        KickResult(responseSnippet = "Init", durationMs = 100L),
        "haiku"
      )

      safeKickRes <- kickService.executeKick("claude-primary", KickRequest(force = false))
      safeKick = safeKickRes.toOption.get
      _        = assertEquals(safeKick.success, true)
      _        = assertEquals(safeKick.durationMs, 0L)
      _        = assert(safeKick.agentResponseSnippet.contains("Skipped kick as not needed"))
      _        = assertEquals(safeKick.poolsKicked, Nil)
      _ <- Files[IO].deleteRecursively(tempDir)
    } yield ()
  }

  test("TapirOpenApi: generates valid OpenAPI 3.0.3 spec with complete DTO components") {
    for {
      tempDir     <- Files[IO].createTempDirectory
      store       <- Store.init(tempDir, System.currentTimeMillis(), agents = FakeAgent.forProvider(_))
      kickService <- KickService.create(store)
      api            = AccountingApi(store, kickService, LogBuffer())
      spec           = ujson.read(api.openApiJson)
      _              = assertEquals(spec("openapi").str, "3.0.3")
      _              = assertEquals(spec("info")("title").str, "Clankers AI Subscription Accounting & Kick API")
      paths          = spec("paths").obj
      _              = assert(paths.contains("/api/overview"))
      _              = assert(paths.contains("/api/accounts"))
      _              = assert(paths.contains("/api/accounts/{id}"))
      _              = assert(paths.contains("/api/accounts/{id}/kick"))
      _              = assert(paths.contains("/api/kick/all"))
      _              = assert(paths.contains("/api/health"))
      components     = spec("components")("schemas").obj
      _              = assert(components.contains("UnifiedOverview"), "UnifiedOverview missing from schemas")
      _              = assert(components.contains("AccountAccounting"), "AccountAccounting missing from schemas")
      _              = assert(components.contains("Account"), "Account missing from schemas")
      _              = assert(components.contains("QuotaPool"), "QuotaPool missing from schemas")
      _              = assert(components.contains("PoolAccounting"), "PoolAccounting missing from schemas")
      _              = assert(components.contains("WindowStatus"), "WindowStatus missing from schemas")
      _              = assert(components.contains("AuthState"), "AuthState missing from schemas")
      _              = assert(components.contains("KickResponse"), "KickResponse missing from schemas")
      _              = assert(components.contains("Provider"), "Provider missing from schemas")
      _              = assert(components.contains("AuthMethod"), "AuthMethod missing from schemas")
      _              = assert(components.contains("ApiError"), "ApiError missing from schemas")
      providerSchema = components("Provider")
      _              = assertEquals(providerSchema("type").str, "string")
      _              = assertEquals(
        providerSchema("enum").arr.map(_.str).toSet,
        Provider.values.map(_.toString).toSet
      )
      json = ujson.write(spec, indent = 2)
      _    = assert(json.contains("\"#/components/schemas/UnifiedOverview\""))
      _ <- Files[IO].deleteRecursively(tempDir)
    } yield ()
  }

  test("AccountingApi: /app.js serves JavaScript with text/javascript MIME type and 200 OK") {
    import org.http4s.{Method, Request, Status, Uri}
    import sttp.tapir.server.http4s.Http4sServerInterpreter

    for {
      tempDir     <- Files[IO].createTempDirectory
      store       <- Store.init(tempDir, System.currentTimeMillis(), agents = FakeAgent.forProvider(_))
      kickService <- KickService.create(store)
      api    = AccountingApi(store, kickService, LogBuffer())
      routes = Http4sServerInterpreter[IO]().toRoutes(api.allEndpoints).orNotFound

      htmlRes <- routes.run(Request[IO](Method.GET, Uri.unsafeFromString("/")))
      _ = assertEquals(htmlRes.status, Status.Ok)
      htmlBody <- htmlRes.as[String]
      _ = assert(htmlBody.contains("<script type=\"module\" src=\"/app.js\"></script>"))

      jsRes <- routes.run(Request[IO](Method.GET, Uri.unsafeFromString("/app.js")))
      _  = assertEquals(jsRes.status, Status.Ok)
      ct = jsRes.contentType.fold("")(_.mediaType.toString)
      _  = assert(ct.contains("javascript"), s"Expected JavaScript MIME type but got: $ct")
      _  = assert(!ct.contains("application/json"), s"Must not be JSON MIME: $ct")
      jsBody <- jsRes.as[String]
      _ = assert(jsBody.nonEmpty, "Expected non-empty JavaScript bundle")
      _ =
        assert(jsBody.contains("use strict") || jsBody.contains("Lnet_kurobako_clankers") ||
          jsBody.contains("Clankers"))
      _ <- Files[IO].deleteRecursively(tempDir)
    } yield ()
  }

  private def window(elapsed: Double = 0.0): WindowStatus =
    WindowStatus(
      isActive = true,
      windowStartedAtEpochMs = None,
      windowResetAtEpochMs = None,
      remainingMinutes = 0L,
      elapsedPercent = elapsed,
      needsKick = false
    )

  test("PoolProgress.elapsedPercent: uses the recorded start, then the window length, and is absent without a reset") {
    val reset  = 10L * hourMs
    val pool   = QuotaPool(id = "p", name = "p", model = "m", windowMinutes = 600L)
    val noWin  = pool.copy(windowResetAtEpochMs = None)
    val sized  = pool.copy(windowResetAtEpochMs = Some(reset))
    val marked = sized.copy(windowStartedAtEpochMs = Some(5L * hourMs))
    assertEquals(PoolProgress.elapsedPercent(noWin, window(), 0L), None)
    assertEquals(PoolProgress.elapsedPercent(sized, window(), 5L * hourMs), Some(50.0))
    assertEquals(PoolProgress.elapsedPercent(marked, window(), 7L * hourMs + 30L * 60000L), Some(50.0))
    assertEquals(PoolProgress.elapsedPercent(sized, window(), 20L * hourMs), Some(100.0))
    assertEquals(PoolProgress.elapsedPercent(sized, window(), -hourMs), Some(0.0))
    val unsized = sized.copy(windowMinutes = 0L)
    assertEquals(PoolProgress.elapsedPercent(unsized, window(33.0), 5L * hourMs), Some(33.0))
  }

  test("PoolProgress.usedPercent: unknown stays unknown instead of reading as zero") {
    val pool = QuotaPool(id = "p", name = "p", model = "m")
    assertEquals(PoolProgress.usedPercent(pool), None)
    assertEquals(PoolProgress.usedPercent(pool.copy(remainingFraction = Some(0.37))), Some(63.0))
    assertEquals(PoolProgress.usedPercent(pool.copy(remainingFraction = Some(1.2))), Some(0.0))
    assertEquals(PoolProgress.usedPercent(pool.copy(remainingFraction = Some(-0.1))), Some(100.0))
  }

  test("PoolProgress: pace is on track within the threshold and beyond it outside") {
    def progress(time: Int, used: Int) = PoolProgress(time.toDouble, Some(used.toDouble))
    assertEquals(progress(40, 45).state, Some(PaceState.OnTrack))
    assertEquals(progress(40, 35).state, Some(PaceState.OnTrack))
    assertEquals(progress(40, 46).state, Some(PaceState.Ahead))
    assertEquals(progress(40, 34).state, Some(PaceState.Under))
    assertEquals(PoolProgress(40.0, None).state, None)
    assertEquals(PoolProgress.state(3.0, thresholdPoints = 2.0), PaceState.Ahead)
  }

  test("PoolProgress.of: needs a started window and carries unknown usage through") {
    val reset = 10L * hourMs
    val pool  = QuotaPool(id = "p", name = "p", model = "m", windowMinutes = 600L)
    assertEquals(PoolProgress.of(pool, window(), hourMs), None)
    val started = pool.copy(windowResetAtEpochMs = Some(reset))
    assertEquals(PoolProgress.of(started, window(), 3L * hourMs), Some(PoolProgress(30.0, None)))
    val used = started.copy(remainingFraction = Some(0.5))
    assertEquals(PoolProgress.of(used, window(), 3L * hourMs).flatMap(_.delta), Some(20.0))
  }

  test("Format: durations, scheduler interval, and the latest rate") {
    assertEquals(Format.countdown(30000L), "under 1m")
    assertEquals(Format.countdown(5L * 60000L), "5m")
    assertEquals(Format.countdown(4L * hourMs + 6L * 60000L), "4h 6m")
    assertEquals(Format.countdown(3L * 24L * hourMs + 4L * hourMs), "3d 4h")
    assertEquals(Format.countdown(2L * 24L * hourMs), "2d")
    assertEquals(Format.every(300L), "5m")
    assertEquals(Format.every(45L), "45s")
    assertEquals(Format.every(7200L), "2h")
    assertEquals(Format.latestRate(List(Some(0.5), Some(1.43), None, None)), Some("1.4x"))
    assertEquals(Format.latestRate(List(Some(2.0), None)), Some("2.0x"))
    assertEquals(Format.latestRate(List(None, None)), None)
  }

}
