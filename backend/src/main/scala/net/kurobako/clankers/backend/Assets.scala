package net.kurobako.clankers.backend

import cats.effect.IO
import java.nio.charset.StandardCharsets
import net.kurobako.clankers.shared.IconDirectory
import net.kurobako.clankers.shared.Provider
import scala.util.Using
import sttp.model.MediaType
import sttp.model.StatusCode
import sttp.tapir.*
import sttp.tapir.server.ServerEndpoint

object Assets {

  private case class Format(mediaType: MediaType) extends CodecFormat

  private def bytes(mediaType: MediaType): EndpointIO.Body[Array[Byte], Array[Byte]] =
    EndpointIO.Body(RawBodyType.ByteArrayBody, Codec.byteArray.format(Format(mediaType)), EndpointIO.Info.empty)

  private def text(mediaType: MediaType) = bytes(mediaType.charset(StandardCharsets.UTF_8))

  private val Html       = text(MediaType.TextHtml)
  private val Javascript = text(MediaType.TextJavascript)
  private val Stylesheet = text(MediaType.TextCss)
  private val Plain      = text(MediaType.TextPlain)
  private val Svg        = bytes(MediaType("image", "svg+xml"))

  private def asset(
      path: EndpointInput[Unit],
      file: String,
      body: EndpointIO.Body[Array[Byte], Array[Byte]],
      summary: String
  ): ServerEndpoint[Any, IO] = {
    lazy val content = Option(getClass.getResourceAsStream(s"/static/$file")).map(Using.resource(_)(_.readAllBytes()))
    endpoint.get
      .in(path)
      .out(body)
      .errorOut(statusCode(StatusCode.NotFound))
      .summary(summary)
      .serverLogic(_ => IO.blocking(content.toRight(())))
  }

  val Endpoints: List[ServerEndpoint[Any, IO]] = List(
    asset("", "index.html", Html, "Dashboard"),
    asset("docs", "docs.html", Html, "Interactive Swagger UI"),
    asset("app.js", "main.js", Javascript, "Dashboard JavaScript Bundle"),
    asset("main.js.map", "main.js.map", Plain, "Dashboard JavaScript Source Map"),
    asset("styles.css", "styles.css", Stylesheet, "Dashboard Stylesheet")
  ) ++ Provider.values.map { p =>
    asset(IconDirectory / p.iconFile, s"$IconDirectory/${p.iconFile}", Svg, s"$p Logo")
  }
}
