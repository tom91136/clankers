package net.kurobako.clankers.backend

import scala.collection.immutable.VectorMap
import scala.collection.mutable
import sttp.tapir.*
import sttp.tapir.internal.*
import upickle.default.*
import upickle.implicits.key

object TapirOpenApi {

  case class Info(title: String, version: String, description: String) derives ReadWriter

  case class SchemaObject(
      @key("type") kind: Option[String] = None,
      format: Option[String] = None,
      @key("$ref") reference: Option[String] = None,
      @key("enum") values: Option[Seq[String]] = None,
      items: Option[SchemaObject] = None,
      properties: Option[Map[String, SchemaObject]] = None,
      required: Option[Seq[String]] = None,
      additionalProperties: Option[SchemaObject] = None,
      allOf: Option[Seq[SchemaObject]] = None,
      oneOf: Option[Seq[SchemaObject]] = None,
      nullable: Option[Boolean] = None,
      description: Option[String] = None
  ) derives ReadWriter

  case class Content(schema: SchemaObject) derives ReadWriter

  case class Parameter(
      name: String,
      @key("in") location: String,
      required: Boolean,
      schema: SchemaObject,
      description: Option[String] = None
  ) derives ReadWriter

  case class RequestBody(required: Boolean, content: Map[String, Content]) derives ReadWriter

  @SuppressWarnings(Array("bonsai:unselected-field"))
  case class Response(description: String, content: Option[Map[String, Content]] = None) derives ReadWriter

  case class Operation(
      responses: Map[String, Response],
      summary: Option[String] = None,
      description: Option[String] = None,
      tags: Option[Seq[String]] = None,
      parameters: Option[Seq[Parameter]] = None,
      requestBody: Option[RequestBody] = None
  ) derives ReadWriter

  case class Components(schemas: Map[String, SchemaObject]) derives ReadWriter

  case class Document(
      openapi: String,
      info: Info,
      paths: Map[String, Map[String, Operation]],
      components: Components
  ) derives ReadWriter

  def generate(endpoints: List[AnyEndpoint], info: Info): Document = {
    val registry  = Registry()
    val described = endpoints.map { endpoint =>
      val inputs = endpoint.input.asVectorOfBasicInputs()
      val method = inputs.collectFirst { case m: EndpointInput.FixedMethod[?] => m.m.method }.getOrElse("GET")
      val path   = inputs.collect {
        case fixed: EndpointInput.FixedPath[?]     => fixed.s
        case capture: EndpointInput.PathCapture[?] => s"{${captureName(capture)}}"
      }.mkString("/", "/", "")
      path -> (method.toLowerCase -> operation(endpoint, inputs, registry))
    }
    val operations = described.groupMap((path, _) => path)((_, operation) => operation)
    val paths      = described.map((path, _) => path).distinct.map(path => path -> VectorMap.from(operations(path)))
    Document("3.0.3", info, VectorMap.from(paths), Components(registry.components))
  }

  private def captureName(capture: EndpointInput.PathCapture[?]): String = capture.name.getOrElse("param")

  private def operation(
      endpoint: AnyEndpoint,
      inputs: Vector[EndpointInput.Basic[?]],
      registry: Registry
  ): Operation = {
    val parameters = inputs.collect {
      case c: EndpointInput.PathCapture[?] =>
        Parameter(captureName(c), "path", required = true, registry.of(c.codec.schema), c.info.description)
      case q: EndpointInput.Query[?] =>
        Parameter(q.name, "query", !q.codec.schema.isOptional, registry.of(q.codec.schema), q.info.description)
    }
    val requestBody = inputs.collectFirst { case body: EndpointIO.Body[?, ?] =>
      RequestBody(!body.codec.schema.isOptional, registry.content(body))
    }
    val (success, succeeded) = response(endpoint.output, 200, "Success", registry)
    val (failure, failed)    = response(endpoint.errorOutput, 400, "Error response", registry)
    val described            = Option.when(failed.content.isDefined)(failure -> failed)
    Operation(
      responses = VectorMap.from((success -> succeeded) :: described.toList),
      summary = endpoint.info.summary,
      description = endpoint.info.description,
      tags = Option.when(endpoint.info.tags.nonEmpty)(endpoint.info.tags),
      parameters = Option.when(parameters.nonEmpty)(parameters),
      requestBody = requestBody
    )
  }

  private def response(
      output: EndpointOutput[?],
      fallbackStatus: Int,
      about: String,
      registry: Registry
  ): (String, Response) = {
    val outputs = output.asBasicOutputsList.flatten
    val status  = outputs.collectFirst { case fixed: EndpointOutput.FixedStatusCode[?] => fixed.statusCode.code }
    val content = outputs.collectFirst { case body: EndpointIO.Body[?, ?] => registry.content(body) }
    status.getOrElse(fallbackStatus).toString -> Response(about, content)
  }

  private def cleanName(fullName: String): String = {
    val raw = fullName.split('.').last.replace("$", "")
    if (raw.isEmpty) "Anonymous" else raw
  }

  private def typed(kind: String, format: Option[String] = None): SchemaObject = SchemaObject(Some(kind), format)

  private def reference(name: String): SchemaObject = SchemaObject(reference = Some(s"#/components/schemas/$name"))

  // a reference takes no siblings, so a nullable one has to be wrapped
  private def nullable(schema: SchemaObject): SchemaObject =
    if (schema.reference.isDefined) SchemaObject(allOf = Some(List(schema)), nullable = Some(true))
    else schema.copy(nullable = Some(true))

  private def stringEnum(values: Seq[String]): SchemaObject =
    typed("string").copy(values = Some(values.distinct.sorted))

  private def enumValues(validator: Validator[?]): Option[List[Any]] =
    validator match {
      case enumeration: Validator.Enumeration[?] => Some(enumeration.possibleValues)
      case Validator.All(validators)             => validators.flatMap(enumValues(_)).headOption
      case Validator.Any(validators)             => validators.flatMap(enumValues(_)).headOption
      case Validator.Mapped(wrapped, _)          => enumValues(wrapped)
      case _                                     => None
    }

  private class Registry {
    private val found = mutable.LinkedHashMap.empty[String, SchemaObject]

    def components: Map[String, SchemaObject] = VectorMap.from(found)

    def content(body: EndpointIO.Body[?, ?]): Map[String, Content] =
      Map(body.codec.format.mediaType.noCharset.toString -> Content(of(body.codec.schema)))

    def of(schema: Schema[?]): SchemaObject =
      schema.schemaType match {
        case SchemaType.SString() =>
          enumValues(schema.validator).fold(typed("string")) { values =>
            named(schema)(stringEnum(values.map(_.toString)))
          }
        case SchemaType.SInteger()               => typed("integer")
        case SchemaType.SNumber()                => typed("number")
        case SchemaType.SBoolean()               => typed("boolean")
        case SchemaType.SDate()                  => typed("string", Some("date"))
        case SchemaType.SDateTime()              => typed("string", Some("date-time"))
        case SchemaType.SBinary()                => typed("string", Some("binary"))
        case SchemaType.SArray(element)          => typed("array").copy(items = Some(of(element)))
        case SchemaType.SOption(element)         => nullable(of(element))
        case SchemaType.SOpenProduct(_, element) =>
          typed("object").copy(additionalProperties = Some(of(element)))
        case self: SchemaType.SRef[?]            => reference(cleanName(self.name.fullName))
        case coproduct: SchemaType.SCoproduct[?] => oneOf(schema, coproduct)
        case product: SchemaType.SProduct[?]     => objectOf(schema, product)
      }

    private def named(schema: Schema[?])(definition: => SchemaObject): SchemaObject =
      schema.name.fold(definition) { name =>
        val shortName = cleanName(name.fullName)
        val _         = found.getOrElseUpdate(shortName, definition)
        reference(shortName)
      }

    private def oneOf(schema: Schema[?], coproduct: SchemaType.SCoproduct[?]): SchemaObject = {
      val simple = coproduct.subtypes.forall { subtype =>
        subtype.schemaType match {
          case product: SchemaType.SProduct[?] => product.fields.isEmpty
          case SchemaType.SString()            => true
          case _                               => false
        }
      }
      if (simple) {
        named(schema)(stringEnum(coproduct.subtypes.flatMap(_.name.map(n => cleanName(n.fullName)))))
      } else {
        val subtypes = coproduct.subtypes.map(of(_))
        named(schema)(SchemaObject(oneOf = Some(subtypes)))
      }
    }

    private def objectOf(schema: Schema[?], product: SchemaType.SProduct[?]): SchemaObject = {
      def define: SchemaObject = {
        val properties = product.fields.map { field =>
          val converted = of(field.schema)
          field.name.name -> field.schema.description.fold(converted)(d => converted.copy(description = Some(d)))
        }
        val required = product.fields.filterNot(_.schema.isOptional).map(_.name.name)
        typed("object").copy(
          properties = Some(VectorMap.from(properties)),
          required = Option.when(required.nonEmpty)(required),
          description = schema.description
        )
      }

      schema.name.fold(define) { name =>
        val shortName = cleanName(name.fullName)
        if (!found.contains(shortName)) {
          // the placeholder stops a recursive type from expanding for ever
          found(shortName) = typed("object")
          found(shortName) = define
        }
        reference(shortName)
      }
    }
  }
}
