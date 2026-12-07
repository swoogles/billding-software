package com.billding.feasts

import com.anthropic.client.AnthropicClient
import com.anthropic.client.okhttp.AnthropicOkHttpClient
import com.anthropic.errors.{AnthropicIoException, AnthropicServiceException, InternalServerException, RateLimitException}
import com.anthropic.models.messages.{
  Base64ImageSource, ContentBlockParam, ImageBlockParam, MessageCreateParams, OutputConfig, StopReason, TextBlockParam,
}
import zio.*

import scala.jdk.CollectionConverters.*

/** A photo of a recipe page, as the phone sends it: base64, already shrunk. */
final case class RecipePhoto(mediaType: String, data: String)

/** A failed read, with what to tell the person. */
final case class ReadError(status: Int, message: String) extends Exception(message, null, false, false)

/** Hands recipe photos or a page to Claude and returns its reply, which the phone reads with
  * RecipeImport.parse, exactly as it reads a reply pasted from the Claude app.
  */
final class ClaudeReader(client: AnthropicClient):
  import ClaudeReader.*

  private def ask(content: List[ContentBlockParam], what: String, by: String): IO[ReadError, String] =
    val params = MessageCreateParams.builder()
      .model(Model)
      .maxTokens(16000L)
      // Reading a recipe is transcription, not reasoning: low effort is quick and cheap.
      .outputConfig(OutputConfig.builder().effort(OutputConfig.Effort.LOW).build())
      .addUserMessageOfContentBlockParams(content.asJava)
      .build()
    ZIO.attemptBlocking(client.messages().create(params))
      .tapErrorCause(c => ZIO.logErrorCause(s"Claude call failed ($what)", c) @@ ZIOAspect.annotated("stage", "feasts-import-claude"))
      .mapError {
        case _: RateLimitException | _: InternalServerException => ReadError(503, "Claude is busy right now. Try again in a minute.")
        case _: AnthropicIoException                            => ReadError(504, "Claude took too long, or couldn't be reached. Try again.")
        // Account problems (no credit, a revoked key) won't fix themselves, so pass on Anthropic's reason.
        case e: AnthropicServiceException if e.statusCode() < 500 =>
          ReadError(502, s"Claude could not take the request: ${Option(e.getMessage).getOrElse(s"error ${e.statusCode()}")}")
        case _ => ReadError(502, "Could not reach Claude. Try again.")
      }
      .flatMap { message =>
        val stop  = message.stopReason().orElse(null)
        val text  = message.content().asScala.flatMap(_.text().map(_.text()).orElse(null) match
          case null => None
          case t    => Some(t)
        ).mkString("\n")
        val usage = message.usage()
        (ZIO.logInfo(s"Recipe read ($what)") @@ ZIOAspect.annotated(
          "stage"        -> "feasts-import",
          "importedBy"   -> by,
          "model"        -> message.model().asString(),
          "inputTokens"  -> usage.inputTokens().toString,
          "outputTokens" -> usage.outputTokens().toString,
          "stopReason"   -> String.valueOf(stop),
        )) *> {
          if stop == StopReason.REFUSAL then ZIO.fail(ReadError(422, "Claude declined to read this recipe."))
          else if stop == StopReason.MAX_TOKENS || text.trim.isEmpty then ZIO.fail(ReadError(502, "Claude did not finish reading the recipe. Try again."))
          else ZIO.succeed(text)
        }
      }

  def readPhotos(photos: List[RecipePhoto], by: String): IO[ReadError, String] =
    val bad = photos.isEmpty || photos.size > MaxPhotos || photos.exists(p => !MediaTypes.contains(p.mediaType) || p.data.isEmpty)
    if bad then ZIO.fail(ReadError(400, s"Send a link, or between 1 and $MaxPhotos photos."))
    else
      val images = photos.map { p =>
        ContentBlockParam.ofImage(
          ImageBlockParam.builder()
            .source(Base64ImageSource.builder().mediaType(MediaTypes(p.mediaType)).data(p.data).build())
            .build()
        )
      }
      ask(images :+ ContentBlockParam.ofText(TextBlockParam.builder().text(RecipeImport.PhotoPrompt).build()), s"${photos.size} photo(s)", by)

  def readPage(page: RecipePageText, by: String): IO[ReadError, String] =
    val prompt = s"${RecipeImport.PagePrompt}\n\nPage address: ${page.url}\n\n<page>\n${page.content}\n</page>"
    ask(List(ContentBlockParam.ofText(TextBlockParam.builder().text(prompt).build())), s"link to ${page.host}, ${page.source}, ${page.content.length} chars", by)
      .flatMap(reply =>
        RecipeImport.unavailable(reply).fold(ZIO.succeed(reply))(why => ZIO.fail(ReadError(422, RecipePage.unavailableMessage(page.host, why))))
      )

object ClaudeReader:
  /** The original app's choice: Haiku reads a recipe well, at a small fraction of Opus's price. */
  val Model     = "claude-haiku-5-5"
  val MaxPhotos = 6

  private val MediaTypes = Map(
    "image/jpeg" -> Base64ImageSource.MediaType.IMAGE_JPEG,
    "image/png"  -> Base64ImageSource.MediaType.IMAGE_PNG,
    "image/webp" -> Base64ImageSource.MediaType.IMAGE_WEBP,
    "image/gif"  -> Base64ImageSource.MediaType.IMAGE_GIF,
  )

  /** ANTHROPIC_API_KEY turns import on. Without it the rest of the app works, and import says it's
    * not set up; a value that isn't an Anthropic key stops startup, so a bad paste is caught at once.
    */
  def fromEnv(env: Map[String, String]): Either[String, Option[ClaudeReader]] =
    env.get("ANTHROPIC_API_KEY").map(_.trim).filter(_.nonEmpty) match
      case None                                   => Right(None)
      case Some(key) if !key.startsWith("sk-ant-") => Left("ANTHROPIC_API_KEY doesn't look like an Anthropic API key (they start with sk-ant-)")
      case Some(key) =>
        Right(Some(ClaudeReader(
          AnthropicOkHttpClient.builder()
            .apiKey(key)
            // One try: someone is watching a spinner, and a retry would double the wait.
            .maxRetries(0)
            .timeout(java.time.Duration.ofSeconds(75))
            .build()
        )))
