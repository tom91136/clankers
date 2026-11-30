package net.kurobako.clankers.backend

import cats.effect.IO
import cats.syntax.all.*
import fs2.io.readInputStream
import net.kurobako.clankers.shared.IconDirectory
import net.kurobako.clankers.shared.Provider
import sttp.model.MediaType
import sttp.model.StatusCode
import sttp.tapir.*
import sttp.tapir.server.ServerEndpoint

object Assets {

  private case class Format(mediaType: MediaType) extends CodecFormat

  private def text(format: CodecFormat) = stringBodyUtf8AnyFormat(Codec.string.format(format))

  private val Javascript = text(CodecFormat.TextJavascript())
  private val Stylesheet = text(Format(MediaType("text", "css")))
  private val Svg        = text(Format(MediaType("image", "svg+xml")))

  private def read(file: String): IO[Option[String]] =
    IO.blocking(Option(getClass.getResourceAsStream(s"/static/$file"))).flatMap(_.traverse { stream =>
      readInputStream(IO.pure(stream), 8192).through(fs2.text.utf8.decode).compile.string
    })

  private def asset(
      path: EndpointInput[Unit],
      file: String,
      body: EndpointIO.Body[String, String],
      summary: String
  ): ServerEndpoint[Any, IO] =
    endpoint.get
      .in(path)
      .out(body)
      .errorOut(statusCode(StatusCode.NotFound))
      .summary(summary)
      .serverLogic(_ => read(file).map(_.toRight(())))

  val Endpoints: List[ServerEndpoint[Any, IO]] = List(
    asset("", "index.html", htmlBodyUtf8, "Dashboard"),
    asset("docs", "docs.html", htmlBodyUtf8, "Interactive Swagger UI"),
    asset("app.js", "main.js", Javascript, "Dashboard JavaScript Bundle"),
    asset("main.js.map", "main.js.map", stringBody, "Dashboard JavaScript Source Map"),
    asset("styles.css", "styles.css", Stylesheet, "Dashboard Stylesheet")
  ) ++ Provider.values.map { p =>
    asset(IconDirectory / p.iconFile, s"$IconDirectory/${p.iconFile}", Svg, s"$p Logo")
  }
}
