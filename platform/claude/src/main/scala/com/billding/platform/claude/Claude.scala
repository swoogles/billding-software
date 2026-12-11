package com.billding.platform.claude

import com.anthropic.client.AnthropicClient
import com.anthropic.client.okhttp.AnthropicOkHttpClient
import com.anthropic.errors.{AnthropicIoException, AnthropicServiceException, InternalServerException, RateLimitException}
import com.anthropic.models.messages.{ContentBlockParam, MessageCreateParams, OutputConfig, StopReason, TextBlockParam}
import zio.*

import scala.jdk.CollectionConverters.*

/** A failed request, with what to tell the person (`status` is the HTTP status to answer with). */
final case class ClaudeError(status: Int, message: String) extends Exception(message, null, false, false)

/** Claude for any app on the host: one-shot reading and extracting (recipes, menus), on the
  * official SDK. Each call is logged with its app's stage, who asked, and the tokens it used.
  */
final class Claude(client: AnthropicClient, model: String):
  /** Sends `content` as one user message and returns the reply's text. `what` and `by` are for
    * the log; `stage` names the app's step ("feasts-import", "school-menu").
    */
  def ask(content: List[ContentBlockParam], stage: String, what: String, by: String, maxTokens: Long = 16000L): IO[ClaudeError, String] =
    val params = MessageCreateParams.builder()
      .model(model)
      .maxTokens(maxTokens)
      // Reading a page is transcription, not reasoning: low effort is quick and cheap.
      .outputConfig(OutputConfig.builder().effort(OutputConfig.Effort.LOW).build())
      .addUserMessageOfContentBlockParams(content.asJava)
      .build()
    ZIO.attemptBlocking(client.messages().create(params))
      .tapErrorCause(c => ZIO.logErrorCause(s"Claude call failed ($what)", c) @@ ZIOAspect.annotated("stage", s"$stage-claude"))
      .mapError {
        case _: RateLimitException | _: InternalServerException => ClaudeError(503, "Claude is busy right now. Try again in a minute.")
        case _: AnthropicIoException                            => ClaudeError(504, "Claude took too long, or couldn't be reached. Try again.")
        // Account problems (no credit, a revoked key) won't fix themselves, so pass on Anthropic's reason.
        case e: AnthropicServiceException if e.statusCode() < 500 =>
          ClaudeError(502, s"Claude could not take the request: ${Option(e.getMessage).getOrElse(s"error ${e.statusCode()}")}")
        case _ => ClaudeError(502, "Could not reach Claude. Try again.")
      }
      .flatMap { message =>
        val stop  = message.stopReason().orElse(null)
        val text  = message.content().asScala.flatMap(b => if b.text().isPresent then Some(b.text().get().text()) else None).mkString("\n")
        val usage = message.usage()
        (ZIO.logInfo(s"Claude read $what") @@ ZIOAspect.annotated(
          "stage"        -> stage,
          "by"           -> by,
          "model"        -> message.model().asString(),
          "inputTokens"  -> usage.inputTokens().toString,
          "outputTokens" -> usage.outputTokens().toString,
          "stopReason"   -> String.valueOf(stop),
        )) *> {
          if stop == StopReason.REFUSAL then ZIO.fail(ClaudeError(422, "Claude declined to read this."))
          else if stop == StopReason.MAX_TOKENS || text.trim.isEmpty then ZIO.fail(ClaudeError(502, "Claude did not finish reading it. Try again."))
          else ZIO.succeed(text)
        }
      }

/** What an app calls at startup for its Claude feature: `context.claude("Recipe import")`. */
extension (context: com.billding.platform.hosting.AppContext)
  /** Claude when ANTHROPIC_API_KEY is set (logging that `feature` is on), `None` when it isn't
    * (warning that `feature` is off); a malformed key stops startup.
    */
  def claude(feature: String, model: String = Claude.Haiku): IO[Throwable, Option[Claude]] =
    context.setting(Claude.fromEnv(context.env, model)).tap {
      case None    => context.warn(s"$feature is off: ANTHROPIC_API_KEY is not set")
      case Some(_) => ZIO.logInfo(s"$feature is on, with $model")
    }

object Claude:
  /** Reads recipes and menus well (even handwriting) at a small fraction of Opus's price. */
  val Haiku = "claude-haiku-5-5"

  def text(t: String): ContentBlockParam = ContentBlockParam.ofText(TextBlockParam.builder().text(t).build())

  /** ANTHROPIC_API_KEY turns Claude on. Without it, apps carry on and say their Claude feature
    * isn't set up; a value that isn't an Anthropic key stops startup, so a bad paste is caught at once.
    */
  def fromEnv(env: Map[String, String], model: String = Haiku): Either[String, Option[Claude]] =
    env.get("ANTHROPIC_API_KEY").map(_.trim).filter(_.nonEmpty) match
      case None                                   => Right(None)
      case Some(key) if !key.startsWith("sk-ant-") => Left("ANTHROPIC_API_KEY doesn't look like an Anthropic API key (they start with sk-ant-)")
      case Some(key) =>
        Right(Some(Claude(
          AnthropicOkHttpClient.builder()
            .apiKey(key)
            // One try: someone is watching a spinner, and a retry would double the wait.
            .maxRetries(0)
            .timeout(java.time.Duration.ofSeconds(75))
            .build(),
          model,
        )))
