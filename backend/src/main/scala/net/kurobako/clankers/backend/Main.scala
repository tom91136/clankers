package net.kurobako.clankers.backend

import cats.effect.*
import com.comcast.ip4s.*
import fs2.io.file.Path
import org.http4s.ember.server.EmberServerBuilder
import org.http4s.server.middleware.GZip
import scribe.cats.io
import sttp.tapir.server.http4s.Http4sServerInterpreter

object Main extends IOApp.Simple {

  def run: IO[Unit] = IO.realTime.map(_.toMillis).flatMap { startTime =>
    val port    = sys.env.get("PORT").flatMap(Port.fromString(_)).getOrElse(port"8080")
    val host    = sys.env.get("HOST").flatMap(Host.fromString(_)).getOrElse(host"0.0.0.0")
    val dataDir = Path(sys.env.getOrElse("CLANKERS_DATA_DIR", "data")).absolute
    val logs    = LogBuffer()

    val detected = Store.binaries(Store.agentFor(_)).map { (provider, binary) =>
      s"  - $provider: ${binary.fold("NOT DETECTED")(_.toString)}"
    }
    val banner = IO.println(
      s"""=================================================================
         |      CLANKERS - Unified AI Subscription Accounting & Kick Service
         |=================================================================
         | * Data Directory: $dataDir
         | * HTTP Bind:      http://$host:$port
         | * Interactive UI: http://$host:$port/docs
         |-----------------------------------------------------------------
         | Agent CLI Detection:
         |${detected.mkString("\n|")}
         |=================================================================""".stripMargin
    )

    IO(logs.install()) >> banner >> Store.init(dataDir, startTime).flatMap { store =>
      KickService.create(store).flatMap { kickService =>
        val api     = AccountingApi(store, kickService, logs)
        val httpApp = GZip(Http4sServerInterpreter[IO]().toRoutes(api.allEndpoints).orNotFound)

        val scheduler = store.syncAllAccountsOnBoot()
          .void
          .handleErrorWith(e => io.warn(s"Boot usage discovery warning: ${e.getMessage}")) >>
          kickService.schedulerStream.compile.drain

        EmberServerBuilder
          .default[IO]
          .withHost(host)
          .withPort(port)
          .withHttpApp(httpApp)
          .build
          .use { _ =>
            io.info(s"Clankers HTTP server started on http://$host:$port") >>
              io.info(s"Interactive Swagger UI: http://$host:$port/docs") >>
              io.info(s"Unified accounting overview: http://$host:$port/api/overview") >>
              scheduler.start >>
              IO.never
          }
      }
    }
  }
}
