package com.billding.platform.llm

import com.billding.platform.text.*
import org.llm4s.error.*
import org.llm4s.llmconnect.{JsonReply, LLMClient, LLMConnect}
import org.llm4s.llmconnect.config.{AnthropicConfig, ProviderTimeouts}
import org.llm4s.llmconnect.model.{CompletionOptions, ContentPart, Conversation, FinishReason, ReasoningEffort, ResponseFormat, UserMessage}
import org.llm4s.media.{MediaSource, MediaType}
import org.llm4s.model.ModelRegistryService
import org.llm4s.schema.SchemaOf
import org.llm4s.security.Secret
import org.llm4s.types.ProviderModelTypes.ModelName
import org.llm4s.types.Result
import zio.*

import scala.util.Try

/** What an app needs for typed replies, so it never imports llm4s or uPickle itself: a case class
  * that `derives SchemaOf, ReadWriter` can be `extract`ed.
  */
export org.llm4s.schema.SchemaOf
export upickle.default.ReadWriter

/** One piece of what an app sends: words, a picture, or a PDF. */
enum Part:
  case Text(text: String)
  /** `mediaType` is the picture's MIME type: image/jpeg, image/png, image/webp or image/gif. */
  case Image(mediaType: String, bytes: Array[Byte])
  case Pdf(bytes: Array[Byte])

/** How much model a feature needs. The environment says which model each tier is
  * (LLM_MODEL_CHEAP, LLM_MODEL_SMART), so apps never name a vendor or a model.
  */
enum Tier(val envVar: String):
  /** Reading and transcribing: recipes, menus. Quick and cheap. */
  case Cheap extends Tier("LLM_MODEL_CHEAP")
  /** Reasoning that's worth paying for. */
  case Smart extends Tier("LLM_MODEL_SMART")

/** What a feature sends besides text. If the configured model is known not to take it, startup
  * stops; a model the catalogue doesn't know yet is let through with a warning.
  */
enum Need(val capability: String, val label: String):
  case Images extends Need("vision", "pictures")
  case Pdfs   extends Need("pdf", "PDFs")

/** A failed request, with what to tell the person (`status` is the HTTP status to answer with). */
final case class LlmError(status: Int, message: String) extends Exception(message, null, false, false):
  /** The answer to the request that asked: `{"error": message}` with `status`. */
  def refused: com.billding.platform.hosting.Refused =
    com.billding.platform.hosting.Refused(com.billding.platform.hosting.Requests.error(zio.http.Status.fromInt(status), message))

/** An LLM for any app on the host: one-shot reading and extracting (recipes, menus), on llm4s.
  * Each call is logged with its app's stage, who asked, the model and the tokens it used.
  * `name` is what people know the model as ("Claude"), for messages they read.
  */
final class Llm private[llm] (client: LLMClient, val model: String, val name: String, val provider: String):

  /** Sends `parts` as one user message and returns the reply's text. `what` and `by` are for the
    * log; `stage` names the app's step ("feasts-import", "school-menu").
    */
  def ask(parts: List[Part], stage: String, what: String, by: String, maxTokens: Int = 16000): IO[LlmError, String] =
    complete(parts, options(maxTokens), stage, what, by)

  /** Like `ask`, but the model must answer in `A`'s shape (a case class that `derives SchemaOf,
    * ReadWriter`), and the reply comes back read into an `A`.
    */
  def extract[A](parts: List[Part], stage: String, what: String, by: String, maxTokens: Int = 16000)(using
    SchemaOf[A],
    upickle.default.Reader[A],
  ): IO[LlmError, A] =
    for
      schema <- ZIO.fromEither(Llm.schema[A])
                  .tapError(e => ZIO.logError(s"No reply shape for $what: $e") @@ ZIOAspect.annotated("stage", s"$stage-llm"))
                  .orElseFail(LlmError(500, "This feature is set up wrong on the server."))
      reply  <- complete(parts, options(maxTokens).withResponseFormat(ResponseFormat.JsonSchema(schema)), stage, what, by)
      value  <- ZIO.fromEither(Llm.read[A](reply))
                  .tapError(e => ZIO.logWarning(s"$name's reply to $what didn't fit: $e") @@ ZIOAspect.annotated("stage", s"$stage-llm"))
                  .orElseFail(LlmError(502, s"$name's reply didn't make sense. Try again."))
    yield value

  // Reading a page is transcription, not reasoning: low effort is quick and cheap.
  private def options(maxTokens: Int) = CompletionOptions().withMaxTokens(maxTokens).withReasoning(ReasoningEffort.Low)

  private def complete(parts: List[Part], options: CompletionOptions, stage: String, what: String, by: String): IO[LlmError, String] =
    for
      message    <- ZIO.fromEither(Llm.message(parts)).mapError(LlmError(400, _))
      completion <- ZIO.attemptBlocking(client.complete(Conversation(Seq(message)), options))
                      .mapError(e => ExecutionError(Option(e.getMessage).getOrElse(e.getClass.getName), "complete", cause = Some(e)): LLMError)
                      .flatMap(ZIO.fromEither(_))
                      .tapError(e => ZIO.logError(s"$name call failed ($what): ${e.formatted}") @@ ZIOAspect.annotated("stage", s"$stage-llm"))
                      .mapError(error)
      usage       = completion.usage
      _          <- ZIO.logInfo(s"$name read $what") @@ ZIOAspect.annotated(
                      "stage"        -> stage,
                      "by"           -> by,
                      "provider"     -> provider,
                      "model"        -> completion.model.asString,
                      "inputTokens"  -> usage.fold("?")(_.promptTokens.toString),
                      "outputTokens" -> usage.fold("?")(_.completionTokens.toString),
                      "finishReason" -> completion.finishReason.name,
                    )
      text        = completion.content
      _          <- ZIO.fail(LlmError(502, s"$name did not finish reading it. Try again."))
                      .when(completion.finishReason == FinishReason.Length || text.trim.isEmpty)
    yield text

  /** What went wrong, in the person's terms. */
  private def error(e: LLMError): LlmError = e match
    case _: RateLimitError                                   => LlmError(503, s"$name is busy right now. Try again in a minute.")
    case s: ServiceError if s.httpStatus.exists(_ >= 500)    => LlmError(503, s"$name is busy right now. Try again in a minute.")
    case _: TimeoutError | _: NetworkError                   => LlmError(504, s"$name took too long, or couldn't be reached. Try again.")
    case _: ContentFilteredError                             => LlmError(422, s"$name declined to read this.")
    // Account problems (no credit, a revoked key) won't fix themselves, so pass on the reason.
    case _: AuthenticationError | _: ServiceError            => LlmError(502, s"$name could not take the request: ${e.message}")
    case _: ValidationError | _: UnsupportedContentPartError => LlmError(400, s"$name can't read that: ${e.message}")
    case _                                                   => LlmError(502, s"Could not reach $name. Try again.")

/** What an app calls at startup for its LLM feature: `context.llm("Recipe import", Tier.Cheap, Set(Need.Images))`. */
extension (context: com.billding.platform.hosting.AppContext)
  /** The LLM when a provider's key is set (logging that `feature` is on), `None` when none is
    * (warning that `feature` is off). A malformed key, an unknown LLM_PROVIDER, or a model known
    * not to handle `needs` stops startup.
    */
  def llm(feature: String, tier: Tier = Tier.Cheap, needs: Set[Need] = Set.empty): IO[Throwable, Option[Llm]] =
    context.setting(Llm.fromEnv(context.env, tier, needs)).flatMap {
      case None => context.warn(s"$feature is off: no LLM is set up (${Llm.Providers.map(_.keyVar).mkString(" or ")})").as(None)
      case Some((llm, unchecked)) =>
        ZIO.logInfo(s"$feature is on, with ${llm.provider}/${llm.model}") *>
          context.warn(s"$feature: the model catalogue doesn't know ${llm.model}, so it can't confirm it reads ${unchecked.map(_.label).mkString(" and ")}")
            .when(unchecked.nonEmpty)
            .as(Some(llm))
    }

object Llm:
  /** A vendor llm4s talks to: its key, the name people know it by, and its model for each tier.
    * Adding one is a case here and its llm4s module in Deps.
    */
  sealed abstract class Provider(val id: String, val name: String, val keyVar: String, val models: Map[Tier, String]):
    def checkKey(key: String): Either[String, Unit]
    def client(model: String, key: String)(using ModelRegistryService): Result[LLMClient]

  case object Anthropic extends Provider(
    "anthropic",
    "Claude",
    "ANTHROPIC_API_KEY",
    // Haiku reads recipes and menus well (even handwriting) at a small fraction of Opus's price.
    Map(Tier.Cheap -> "claude-haiku-5-5", Tier.Smart -> "claude-opus-5-5"),
  ):
    def checkKey(key: String) =
      Either.cond(key.startsWith("sk-ant-"), (), "ANTHROPIC_API_KEY doesn't look like an Anthropic API key (they start with sk-ant-)")
    def client(model: String, key: String)(using ModelRegistryService) =
      AnthropicConfig.fromValues(ModelName(model), Secret(key), AnthropicConfig.DEFAULT_BASE_URL)
        .map(_.withTimeouts(RequestTimeout))
        .flatMap(LLMConnect.getClient(_))

  val Providers: List[Provider] = List(Anthropic)

  // Someone is watching a spinner: one try (llm4s never retries), given up on after 75 seconds.
  private val RequestTimeout = ProviderTimeouts.default.withRequest(scala.concurrent.duration.FiniteDuration(75, "s"))

  /** The model catalogue llm4s ships with: context windows, and what each model can take. */
  private lazy val registry: Either[String, ModelRegistryService] = ModelRegistryService.default().left.map(_.formatted)

  /** LLM_PROVIDER picks the vendor (or, unset, whichever vendor's key is set); its key turns the
    * LLM on. Without a key, apps carry on and say their feature isn't set up. LLM_MODEL_CHEAP and
    * LLM_MODEL_SMART override the vendor's model for a tier. Alongside the LLM come the needs the
    * catalogue couldn't vouch for.
    */
  def fromEnv(env: Map[String, String], tier: Tier = Tier.Cheap, needs: Set[Need] = Set.empty): Either[String, Option[(Llm, Set[Need])]] =
    def value(name: String) = env.get(name).flatMap(_.nonBlank)
    val chosen = value("LLM_PROVIDER") match
      case Some(id) => Providers.find(_.id == id.toLowerCase).toRight(s"LLM_PROVIDER is $id; it can be ${Providers.map(_.id).mkString(" or ")}").map(Some(_))
      case None     => Right(Providers.find(p => value(p.keyVar).isDefined))
    chosen.flatMap {
      case None => Right(None)
      case Some(provider) =>
        value(provider.keyVar) match
          case None => Right(None)
          case Some(key) =>
            val model = value(tier.envVar).getOrElse(provider.models(tier))
            for
              _         <- provider.checkKey(key)
              registry  <- registry
              unchecked <- supports(registry, model, needs)
              client    <- provider.client(model, key)(using registry).left.map(e => s"Couldn't set up ${provider.id}/$model: ${e.formatted}")
            yield Some((Llm(client, model, provider.name, provider.id), unchecked))
    }

  /** The needs the catalogue can't confirm for `model` (it doesn't know the model); a need it
    * knows the model lacks is an error.
    */
  private def supports(registry: ModelRegistryService, model: String, needs: Set[Need]): Either[String, Set[Need]] =
    registry.lookup(ModelName(model)) match
      case Left(_) => Right(needs)
      case Right(meta) =>
        needs.filterNot(n => meta.supports(n.capability)).toList match
          case Nil     => Right(Set.empty)
          case missing => Left(s"$model can't read ${missing.map(_.label).mkString(" or ")}; pick another model for this tier")

  /** A reply read into `A`: its JSON (inside a code block or not), or why it doesn't fit. */
  def read[A](reply: String)(using upickle.default.Reader[A]): Either[String, A] =
    Try(upickle.default.read[A](JsonReply.extract(reply))).toEither.left.map(e => Option(e.getMessage).getOrElse(e.getClass.getName))

  /** The JSON schema `A`'s reply must follow: `A` is a case class, so it's an object schema. */
  private def schema[A](using schemaOf: SchemaOf[A]): Either[String, ujson.Value] =
    Try(schemaOf.toJsonSchema(strict = true)).toEither.left.map(_.getMessage).filterOrElse(
      _.objOpt.exists(_.get("type").contains(ujson.Str("object"))),
      s"${schemaOf.typeName} is not a case class",
    )

  private def message(parts: List[Part]): Either[String, UserMessage] =
    parts
      .foldLeft[Either[String, Vector[ContentPart]]](Right(Vector.empty)) { (done, part) =>
        done.flatMap(sofar => contentPart(part).map(sofar :+ _))
      }
      .map(UserMessage(_))

  private val PictureTypes = Set("image/jpeg", "image/png", "image/webp", "image/gif")

  private def contentPart(part: Part): Either[String, ContentPart] = part match
    case Part.Text(text) => Right(ContentPart.Text(text))
    case Part.Image(mediaType, bytes) =>
      // What every vendor's vision models take; llm4s knows more (TIFF), which a vendor would refuse.
      Option.when(PictureTypes(mediaType))(mediaType).flatMap(MediaType.imageFromMimeType).toRight(s"Pictures can be JPEG, PNG, WebP or GIF, not $mediaType.")
        .flatMap(t => ContentPart.image(MediaSource.Inline(IArray.from(bytes)), t).left.map(_.message))
    case Part.Pdf(bytes) => ContentPart.document(MediaSource.Inline(IArray.from(bytes)), MediaType.Pdf).left.map(_.message)
