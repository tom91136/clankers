package net.kurobako.clankers.backend

import cats.effect.IO
import cats.syntax.all.*
import net.kurobako.clankers.shared.*
import scribe.cats.io
import sttp.model.StatusCode
import sttp.tapir.*
import sttp.tapir.json.upickle.*
import sttp.tapir.server.ServerEndpoint
import upickle.default.*

class AccountingApi(
    store: Store,
    kickService: KickService,
    logs: LogBuffer
) {

  private val baseApi     = endpoint.in("api")
  private val accountPath = "accounts" / path[String]("id").description("Account ID")
  private val account     = baseApi.in(accountPath).errorOut(jsonBody[ApiError])
  private val accountAuth = account.in("auth").tag("Authentication")

  private def withAccount[A](id: String)(run: Account => IO[A]): IO[Either[ApiError, A]] =
    store.getAccount(id).flatMap {
      case Some(found) => run(found).map(Right(_))
      case None        => IO.pure(Left(Store.notFound(id)))
    }

  private def startUsing(account: Account): IO[Unit] =
    store.refreshAuth(account).flatMap { status =>
      (store.syncAccountPools(account) >> kickService.executeKick(account.id, KickRequest()))
        .whenA(status.loggedIn)
    }

  private def finishesLater(account: Account, completion: IO[Boolean]): IO[Unit] =
    completion.flatMap(startUsing(account).whenA(_))
      .handleErrorWith(e => io.warn(s"Sign-in of '${account.id}' failed to finish: ${e.getMessage}"))
      .start
      .void

  val healthEndpoint: ServerEndpoint[Any, IO] =
    baseApi.get
      .in("health")
      .out(jsonBody[SystemHealthResponse])
      .summary("System Health & Detected Agent CLIs")
      .description(
        "Returns system health, server uptime, and presence of first-party CLI binaries (agy, claude, codex, opencode)."
      )
      .tag("System")
      .serverLogicSuccess { _ =>
        IO.realTime.map(_.toMillis).map { now =>
          val binaries = Store.binaries(store.agents).map { (provider, binary) =>
            provider.slug -> binary.fold("NOT_FOUND")(_.toString)
          }.toMap
          SystemHealthResponse(
            status = "OK",
            uptimeSeconds = (now - store.startTimeEpochMs) / 1000L,
            binaries = binaries,
            dataDir = store.dataDir.toString
          )
        }
      }

  val overviewEndpoint: ServerEndpoint[Any, IO] =
    baseApi.get
      .in("overview")
      .out(jsonBody[UnifiedOverview])
      .summary("Unified Accounting Overview")
      .description(
        "High-level accounting overview of all accounts, window states, active resets, and kick scheduler status."
      )
      .tag("Accounting")
      .serverLogicSuccess(_ => currentOverview)

  val usageEndpoint: ServerEndpoint[Any, IO] =
    baseApi.get
      .in("usage")
      .out(stringBody)
      .summary("Usage Table For Agents")
      .description(
        "Plain-text table of every quota pool: used and left percentages, elapsed time, pace, status, rate, time to reset, and kick setting."
      )
      .tag("Accounting")
      .serverLogicSuccess { _ =>
        (currentOverview, IO.realTime.map(_.toMillis)).mapN { (overview, now) =>
          UsageTable.render(overview, kickService.usagePollSeconds, now)
        }
      }

  private def currentOverview: IO[UnifiedOverview] =
    kickService.getStatus.flatMap { sched =>
      store.getUnifiedOverview(sched.running, sched.checkIntervalSeconds)
    }

  val syncAllEndpoint: ServerEndpoint[Any, IO] =
    baseApi.post
      .in("sync" / "all")
      .errorOut(jsonBody[ApiError])
      .out(jsonBody[UnifiedOverview])
      .summary("Synchronize All Accounts & Get Overview")
      .description(
        "Synchronizes quota usage for all accounts in parallel from provider CLI agents, then returns updated overview."
      )
      .tag("Accounting")
      .serverLogic(_ => store.syncAllAccounts().flatMap(_.traverse(_ => currentOverview)))

  val listAccountsEndpoint: ServerEndpoint[Any, IO] =
    baseApi.get
      .in("accounts")
      .out(jsonBody[List[AccountAccounting]])
      .summary("List All Accounts Accounting")
      .description("Returns quota usage, window countdown, auth state, and metadata for every configured account.")
      .tag("Accounts")
      .serverLogicSuccess { _ =>
        store.listAccounts.flatMap(_.traverse(store.getAccountAccounting(_)))
      }

  val getAccountEndpoint: ServerEndpoint[Any, IO] =
    account.get
      .out(jsonBody[AccountAccounting])
      .summary("Get Account Accounting")
      .description("Returns detailed usage, window status, auth state, and kick metrics for a single account.")
      .tag("Accounts")
      .serverLogic(id => withAccount(id)(store.getAccountAccounting(_)))

  val syncAccountEndpoint: ServerEndpoint[Any, IO] =
    account.post
      .in("sync")
      .out(jsonBody[AccountAccounting])
      .summary("Sync Usage & Pool Reset Times From Provider CLI")
      .description("Queries first-party CLI usage metadata (0 token consumption) to discover exact pool reset times.")
      .tag("Accounting")
      .serverLogic { id =>
        withAccount(id)(store.syncAccountPools(_)).flatMap(_.flatten.traverse(store.getAccountAccounting(_)))
      }

  val createAccountEndpoint: ServerEndpoint[Any, IO] =
    baseApi.post
      .in("accounts")
      .in(jsonBody[CreateAccountRequest])
      .errorOut(jsonBody[ApiError])
      .out(jsonBody[Account])
      .summary("Create or Register an Account")
      .description("Registers an account for Claude, Codex, Antigravity, or OpenCode with dedicated profile isolation.")
      .tag("Accounts")
      .serverLogic(store.createAccount(_))

  val updateAccountEndpoint: ServerEndpoint[Any, IO] =
    account.put
      .in(jsonBody[UpdateAccountRequest])
      .out(jsonBody[Account])
      .summary("Update Account Configuration")
      .description("Updates window duration, autoKick toggle, dumb kick model, or custom environment variables.")
      .tag("Accounts")
      .serverLogic((id, req) => store.updateAccount(id, req))

  val deleteAccountEndpoint: ServerEndpoint[Any, IO] =
    account.delete
      .out(jsonBody[ApiMessage])
      .summary("Delete an Account")
      .description("Removes an account from accounting tracking.")
      .tag("Accounts")
      .serverLogic { id =>
        store.deleteAccount(id).map(_.map(_ => ApiMessage(s"Account '$id' deleted successfully")))
      }

  val authStartEndpoint: ServerEndpoint[Any, IO] =
    accountAuth.post
      .in("start")
      .in(jsonBody[AuthStartRequest])
      .out(jsonBody[AuthStartResponse])
      .summary("Initiate Unified Sign-in Flow")
      .description("Starts device code, browser, or token authorization for an account using its first-party CLI.")
      .serverLogic { (id, req) =>
        withAccount(id) { acc =>
          store.agents(acc.provider).startAuth(acc, store.getProfileDir(acc), req).flatMap { signIn =>
            signIn.completion.traverse_(finishesLater(acc, _)).as(signIn.response)
          }
        }
      }

  val authSubmitEndpoint: ServerEndpoint[Any, IO] =
    accountAuth.post
      .in("submit")
      .in(jsonBody[AuthSubmitRequest])
      .out(jsonBody[ApiMessage])
      .summary("Submit Auth Credentials")
      .description("Injects access token, API key, or confirmation code into the account's isolated CLI profile.")
      .serverLogic { (id, req) =>
        withAccount(id) { acc =>
          store.agents(acc.provider).submitAuth(acc, store.getProfileDir(acc), req).flatTap { message =>
            if (message.success) startUsing(acc) else store.refreshAuth(acc).void
          }
        }
      }

  val authStatusEndpoint: ServerEndpoint[Any, IO] =
    accountAuth.get
      .in("status")
      .out(jsonBody[AuthStatusResponse])
      .summary("Check Real-time Auth Status")
      .description("Executes CLI doctor / auth status in real-time to verify login, email, and subscription plan.")
      .serverLogic(id => withAccount(id)(store.refreshAuth(_)))

  val authLogoutEndpoint: ServerEndpoint[Any, IO] =
    accountAuth.post
      .in("logout")
      .out(jsonBody[ApiMessage])
      .summary("Log Out Account")
      .description("Executes CLI logout and clears credentials from the account's isolated profile.")
      .serverLogic { id =>
        withAccount(id) { acc =>
          store.agents(acc.provider).logout(acc, store.getProfileDir(acc))
            .flatTap(_ => store.updateAuthCache(acc.id, AuthState(loggedIn = false)))
        }
      }

  val kickAccountEndpoint: ServerEndpoint[Any, IO] =
    account.post
      .in("kick")
      .in(jsonBody[KickRequest])
      .out(jsonBody[KickResponse])
      .summary("Kick Account (Initiate Window)")
      .description(
        "Sends a minimal prompt to the lowest effort dumb model (e.g. haiku, gpt-reserve, the smallest agy model) to start the usage window."
      )
      .tag("Kick Service")
      .serverLogic((id, req) => kickService.executeKick(id, req))

  val kickAllEndpoint: ServerEndpoint[Any, IO] =
    baseApi.post
      .in("kick" / "all")
      .in(query[Option[Boolean]]("force").description("If true, kicks all accounts even if window is active"))
      .out(jsonBody[List[KickResponse]])
      .summary("Kick All Accounts Needing Window Initiation")
      .description("Executes dumb model kicks for all accounts whose usage windows have expired or are uninitiated.")
      .tag("Kick Service")
      .serverLogicSuccess(force => kickService.kickAll(force = force.getOrElse(false)))

  val kickStatusEndpoint: ServerEndpoint[Any, IO] =
    baseApi.get
      .in("kick" / "status")
      .out(jsonBody[KickSchedulerStatus])
      .summary("Kick Scheduler Status")
      .description("Returns running state, check interval, total kicks, and recent kick execution history.")
      .tag("Kick Service")
      .serverLogicSuccess(_ => kickService.getStatus)

  val kickConfigEndpoint: ServerEndpoint[Any, IO] =
    baseApi.post
      .in("kick" / "config")
      .in(jsonBody[KickSchedulerConfig])
      .out(jsonBody[KickSchedulerStatus])
      .summary("Configure Kick Scheduler")
      .description("Enables/disables the background auto-kick daemon and updates check frequency.")
      .tag("Kick Service")
      .serverLogicSuccess(kickService.updateConfig(_))

  val logsEndpoint: ServerEndpoint[Any, IO] =
    baseApi.get
      .in("logs")
      .in(query[Option[Int]]("limit").description("Return only the newest N entries"))
      .in(query[Option[Long]]("since").description("Return entries from the first one logged at or after this time"))
      .out(jsonBody[List[LogEntry]])
      .summary("Recent Server Logs")
      .description("Returns retained log entries, oldest first. Entries are held in memory and clear on restart.")
      .tag("System")
      .serverLogicSuccess((limit, since) => IO(logs.entries(limit, since)))

  val getUiSettingsEndpoint: ServerEndpoint[Any, IO] =
    baseApi.get
      .in("ui-settings")
      .out(jsonBody[UiSettings])
      .errorOut(statusCode(StatusCode.NotFound))
      .summary("Dashboard UI Settings")
      .description("Returns the stored dashboard settings, or 404 if none have been saved.")
      .tag("System")
      .serverLogic(_ => store.readUiSettings.map(_.toRight(())))

  val putUiSettingsEndpoint: ServerEndpoint[Any, IO] =
    baseApi.put
      .in("ui-settings")
      .in(jsonBody[UiSettings])
      .out(statusCode(StatusCode.NoContent))
      .summary("Save Dashboard UI Settings")
      .description("Stores the dashboard settings.")
      .tag("System")
      .serverLogicSuccess(store.writeUiSettings(_))

  val allApiEndpoints: List[ServerEndpoint[Any, IO]] = List(
    healthEndpoint,
    logsEndpoint,
    getUiSettingsEndpoint,
    putUiSettingsEndpoint,
    overviewEndpoint,
    usageEndpoint,
    syncAllEndpoint,
    listAccountsEndpoint,
    getAccountEndpoint,
    syncAccountEndpoint,
    createAccountEndpoint,
    updateAccountEndpoint,
    deleteAccountEndpoint,
    authStartEndpoint,
    authSubmitEndpoint,
    authStatusEndpoint,
    authLogoutEndpoint,
    kickAccountEndpoint,
    kickAllEndpoint,
    kickStatusEndpoint,
    kickConfigEndpoint
  )

  lazy val openApiJson: String =
    write(
      TapirOpenApi.generate(
        allApiEndpoints.map(_.endpoint),
        TapirOpenApi.Info(
          title = "Clankers AI Subscription Accounting & Kick API",
          version = "1.0.0",
          description = "Unified AI subscription usage tracking, quota monitoring, and automated kick service."
        )
      ),
      indent = 2
    )

  val openApiEndpoint: ServerEndpoint[Any, IO] =
    endpoint.get
      .in("docs" / "openapi.json")
      .out(stringBody)
      .summary("OpenAPI specification JSON generated from Tapir endpoints")
      .tag("Documentation")
      .serverLogicSuccess(_ => IO.pure(openApiJson))

  val allEndpoints: List[ServerEndpoint[Any, IO]] = allApiEndpoints ++ (openApiEndpoint :: Assets.Endpoints)
}
