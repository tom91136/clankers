package net.kurobako.clankers.backend

import cats.effect.Deferred
import cats.effect.IO
import cats.syntax.all.*
import fs2.io.file.Files
import fs2.io.file.Path
import munit.CatsEffectSuite
import net.kurobako.clankers.shared.*
import upickle.default.*

class StoreSuite extends CatsEffectSuite {
  import Agent.*
  import Store.UsagePace

  private val HourMs = 3600000L

  private val tempDir = ResourceFunFixture(Files[IO].tempDirectory)

  private def account(id: String) = Account(id = id, displayName = "x", provider = Provider.Codex)

  private def pools(nowMs: Long) = List(PoolUsage("default", "Codex", nowMs + HourMs, 0.39))

  private val discovered: IO[List[PoolUsage]] = IO.realTime.map(now => pools(now.toMillis))

  private def writeFile(path: Path, content: String): IO[Unit] =
    fs2.Stream.emit(content).through(Files[IO].writeUtf8(path)).compile.drain

  private def readFile(path: Path): IO[String] = Files[IO].readUtf8(path).compile.string

  private def store(
      dir: Path,
      ids: List[String],
      discover: IO[List[PoolUsage]] = discovered
  ): IO[Store] =
    writeFile(dir / "accounts.json", write(ids.map(account(_)))) >>
      Store.init(dir, 0L, agents = p => FakeAgent(Store.agentFor(p), discover))

  private def accountsOnDisk(dir: Path): IO[Map[String, Account]] =
    readFile(dir / "accounts.json").map(read[List[Account]](_).map(a => a.id -> a).toMap)

  private def usageLines(dir: Path): IO[List[String]] =
    Files[IO].readUtf8Lines(dir / "usage-history.jsonl").filter(_.nonEmpty).compile.toList

  private def tempFiles(dir: Path): IO[List[String]] =
    Files[IO].list(dir).map(_.fileName.toString).filter(_.endsWith(".tmp")).compile.toList

  private def blockWith(path: Path): IO[Unit] =
    Files[IO].deleteIfExists(path) >> Files[IO].createDirectories(path / "blocker")

  private def get(s: Store, id: String): IO[Account] = s.getAccount(id).map(_.get)

  private def gatedDiscovery: IO[(Deferred[IO, Unit], Deferred[IO, Unit], IO[List[PoolUsage]])] =
    for {
      started <- Deferred[IO, Unit]
      release <- Deferred[IO, Unit]
    } yield (started, release, started.complete(()) >> release.get >> discovered)

  tempDir.test("saving accounts replaces the file, owner only, and leaves no temp file") { dir =>
    for {
      s <- store(dir, List("a"))
      file  = dir / "accounts.json"
      older = dir / "older"
      _      <- Files[IO].createLink(older, file)
      before <- readFile(older)
      _      <- s.updateAccount("a", UpdateAccountRequest(displayName = Some("edited")))
      after  <- readFile(older)
      disk   <- accountsOnDisk(dir)
      perms  <- Files[IO].getPosixPermissions(file)
      temps  <- tempFiles(dir)
    } yield {
      assertEquals(after, before)
      assertEquals(disk("a").displayName, "edited")
      assertEquals(perms.toString, "rw-------")
      assertEquals(temps, Nil)
    }
  }

  tempDir.test("concurrent updates all reach the file") { dir =>
    val ids = (1 to 40).toList.map(i => s"a$i")
    for {
      s    <- store(dir, ids)
      _    <- ids.parTraverse_(id => s.updateAccount(id, UpdateAccountRequest(displayName = Some(s"new-$id"))))
      disk <- accountsOnDisk(dir)
    } yield ids.foreach(id => assertEquals(disk(id).displayName, s"new-$id"))
  }

  tempDir.test("concurrent updates to one account keep every field") { dir =>
    for {
      s <- store(dir, List("a"))
      _ <- (1 to 30).toList.parTraverse_ { i =>
        val req =
          if (i % 2 == 0) UpdateAccountRequest(autoKickEnabled = Some(false))
          else UpdateAccountRequest(enabled = Some(false))
        s.updateAccount("a", req)
      }
      disk <- accountsOnDisk(dir)
    } yield assertEquals((disk("a").autoKickEnabled, disk("a").enabled), (false, false))
  }

  tempDir.test("startup removes stale temp files of its own data files only") { _ =>
    for {
      dir  <- Files[IO].createTempDirectory
      _    <- writeFile(dir / "accounts.json", write(List(account("a"))))
      _    <- writeFile(dir / "accounts.json123.tmp", "x")
      _    <- writeFile(dir / "usage-history.jsonl123.tmp", "x")
      _    <- writeFile(dir / "other.tmp", "x")
      _    <- Store.init(dir, 0L, agents = FakeAgent.forProvider(_))
      left <- tempFiles(dir)
    } yield assertEquals(left, List("other.tmp"))
  }

  tempDir.test("failed saves are reported, a kick only warns, and a later save recovers") { dir =>
    for {
      s <- store(dir, List("a", "d"))
      file = dir / "accounts.json"
      _      <- blockWith(file)
      update <- s.updateAccount("a", UpdateAccountRequest(displayName = Some("edited")))
      delete <- s.deleteAccount("d")
      create <- s.createAccount(CreateAccountRequest(id = "n", displayName = "n", provider = Provider.Codex))
      kick   <- s.recordKickResult("a", KickResult("ok", 1L), "m")
      a      <- get(s, "a")
      one    <- s.syncAccountPools(a)
      all    <- s.syncAllAccounts()
      temps  <- tempFiles(dir)
      _      <- Files[IO].deleteRecursively(file)
      fixed  <- s.updateAccount("a", UpdateAccountRequest(enabled = Some(false)))
      disk   <- accountsOnDisk(dir)
    } yield {
      List(
        update.left.map(_.code),
        delete.left.map(_.code),
        create.left.map(_.code),
        one.left.map(_.code),
        all.left.map(_.code)
      )
        .foreach(code => assertEquals(code.left.toOption, Some("SAVE_FAILED")))
      assert(kick.isDefined)
      assertEquals(temps, Nil)
      assert(fixed.isRight)
      assertEquals(disk.keySet, Set("a", "n"))
      assertEquals(disk("a").displayName, "edited")
      assert(disk("a").pools.exists(_.lastKickedAtEpochMs.isDefined))
    }
  }

  tempDir.test("usage sync keeps an edit and a kick made during discovery") { dir =>
    for {
      (started, release, discover) <- gatedDiscovery
      s                            <- store(dir, List("a"), discover)
      a                            <- get(s, "a")
      fiber                        <- s.syncAccountPools(a).start
      _                            <- started.get
      _                            <- s.updateAccount("a", UpdateAccountRequest(displayName = Some("edited")))
      _                            <- s.recordKickResult("a", KickResult("ok", 1L), "m")
      _                            <- release.complete(())
      res                          <- fiber.joinWithNever
      disk                         <- accountsOnDisk(dir)
    } yield {
      assert(res.isRight)
      assertEquals(disk("a").displayName, "edited")
      assert(disk("a").pools.exists(_.lastKickedAtEpochMs.isDefined))
      assertEquals(disk("a").pools.find(_.id == "default").flatMap(_.remainingFraction), Some(0.39))
    }
  }

  tempDir.test("usage sync does not bring back an account deleted during discovery") { dir =>
    for {
      (started, release, discover) <- gatedDiscovery
      s                            <- store(dir, List("a", "b"), discover)
      b                            <- get(s, "b")
      fiber                        <- s.syncAccountPools(b).start
      _                            <- started.get
      _                            <- s.deleteAccount("b")
      _                            <- release.complete(())
      _                            <- fiber.joinWithNever
      mem                          <- s.getAccount("b")
      disk                         <- accountsOnDisk(dir)
    } yield {
      assertEquals(mem, None)
      assertEquals(disk.keySet, Set("a"))
    }
  }

  tempDir.test("a failed usage write keeps its samples for the next save") { dir =>
    for {
      s <- store(dir, List("a"))
      file = dir / "usage-history.jsonl"
      a     <- get(s, "a")
      _     <- blockWith(file)
      _     <- s.syncAccountPools(a)
      _     <- Files[IO].deleteRecursively(file)
      _     <- s.syncAccountPools(a)
      lines <- usageLines(dir)
    } yield assertEquals(lines.size, 2)
  }

  tempDir.test("concurrent syncs write each usage sample once") { dir =>
    for {
      s     <- store(dir, List("a"))
      a     <- get(s, "a")
      _     <- (1 to 10).toList.parTraverse_(_ => s.syncAccountPools(a))
      lines <- usageLines(dir)
    } yield assertEquals(lines.size, 10)
  }

  tempDir.test("startup replaces the usage file while dropping expired samples") { dir =>
    val nowMs           = 100L * 24L * HourMs
    def entry(ms: Long) = write(UsagePace.Entry("a", "default", UsagePace.Sample(ms, 10.0, ms + HourMs)))
    val recent          = entry(nowMs - HourMs)
    val expired         = entry(nowMs - 40L * 24L * HourMs)
    for {
      file     = dir / "usage-history.jsonl"
      older    = dir / "older"
      original = s"$expired\n$recent\n"
      _     <- writeFile(dir / "accounts.json", write(List(account("a"))))
      _     <- writeFile(file, original)
      _     <- Files[IO].createLink(older, file)
      _     <- Store.init(dir, nowMs, agents = FakeAgent.forProvider(_))
      after <- readFile(older)
      lines <- usageLines(dir)
      temps <- tempFiles(dir)
    } yield {
      assertEquals(after, original)
      assertEquals(lines, List(recent))
      assertEquals(temps, Nil)
    }
  }
}
