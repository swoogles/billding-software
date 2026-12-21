package com.billding.platform.llm

import org.llm4s.error.{ContentFilteredError, RateLimitError}
import org.llm4s.llmconnect.LLMClient
import org.llm4s.llmconnect.model.*
import org.llm4s.types.ProviderModelTypes.{ModelName, ProviderId}
import org.llm4s.types.Result
import zio.*
import zio.test.*

import java.time.Instant

object LlmSpec extends ZIOSpecDefault:
  private val key = "sk-ant-test-0000"

  /** A client that answers every call with `answer`, remembering what it was asked. */
  final class Fake(answer: => Result[Completion]) extends LLMClient:
    var asked: List[(Conversation, CompletionOptions)] = Nil
    def complete(conversation: Conversation, options: CompletionOptions): Result[Completion] =
      asked = asked :+ (conversation, options)
      answer
    def streamComplete(conversation: Conversation, options: CompletionOptions)(onChunk: StreamedChunk => Unit): Result[Completion] =
      complete(conversation, options)
    def contextWindow     = 200000
    def reserveCompletion = 8192

  private def reply(text: String, finish: FinishReason = FinishReason.Stop) =
    Right(Completion(
      id = "1",
      created = Instant.EPOCH,
      model = ModelName("test-model"),
      message = AssistantMessage(text),
      usage = Some(TokenUsage(10, 5, 15)),
      finishReason = finish,
    ))

  private def llm(client: LLMClient) = Llm(client, "test-model", "Claude", "anthropic")

  final case class Dish(name: String, vegetarian: Boolean, note: Option[String] = None) derives SchemaOf, ReadWriter

  def spec = suite("Llm")(
    suite("fromEnv")(
      test("off without a key, on with one, the tier's model by default") {
        val off  = Llm.fromEnv(Map.empty)
        val on   = Llm.fromEnv(Map("ANTHROPIC_API_KEY" -> key))
        val wise = Llm.fromEnv(Map("ANTHROPIC_API_KEY" -> key), Tier.Smart)
        assertTrue(
          off == Right(None),
          on.toOption.flatten.map(_._1.model).contains("claude-haiku-5-5"),
          on.toOption.flatten.map(_._1.name).contains("Claude"),
          wise.toOption.flatten.map(_._1.model).contains("claude-opus-5-5"),
        )
      },
      test("the environment picks each tier's model") {
        val on = Llm.fromEnv(Map("ANTHROPIC_API_KEY" -> key, "LLM_MODEL_CHEAP" -> "claude-sonnet-5-5"))
        assertTrue(on.toOption.flatten.map(_._1.model).contains("claude-sonnet-5-5"))
      },
      test("a bad key or an unknown provider stops startup") {
        assertTrue(
          Llm.fromEnv(Map("ANTHROPIC_API_KEY" -> "sk-proj-oops")).left.exists(_.contains("sk-ant-")),
          Llm.fromEnv(Map("LLM_PROVIDER" -> "skynet", "ANTHROPIC_API_KEY" -> key)).left.exists(_.contains("anthropic")),
        )
      },
      test("the default models read pictures and PDFs, so recipe import and menus start") {
        val on = Llm.fromEnv(Map("ANTHROPIC_API_KEY" -> key), Tier.Cheap, Set(Need.Images, Need.Pdfs))
        assertTrue(on.toOption.flatten.exists(_._2.isEmpty))
      },
      test("a model the catalogue doesn't know is let through, its needs unconfirmed") {
        val on = Llm.fromEnv(Map("ANTHROPIC_API_KEY" -> key, "LLM_MODEL_CHEAP" -> "claude-tomorrow-9"), Tier.Cheap, Set(Need.Pdfs))
        assertTrue(on.toOption.flatten.map(_._2).contains(Set(Need.Pdfs)))
      },
    ),
    test("ask sends text, pictures and PDFs as one message at low effort") {
      val fake = Fake(reply("Pancakes"))
      for text <- llm(fake).ask(List(Part.Image("image/png", Array[Byte](1, 2, 3)), Part.Pdf("%PDF-1".getBytes), Part.Text("Read it")), "test", "a page", "me")
      yield
        val (conversation, options) = fake.asked.head
        val parts = conversation.messages.collect { case m: UserMessage => m.parts }.flatten
        assertTrue(
          text == "Pancakes",
          parts.map(_.getClass.getSimpleName) == Seq("Image", "Document", "Text"),
          options.reasoning.contains(ReasoningEffort.Low),
          options.responseFormat.isEmpty,
        )
    },
    test("extract asks for A's schema and reads the reply into an A") {
      val fake = Fake(reply("""```json
        |{"name": "Lasagna", "vegetarian": true, "note": null}
        |```""".stripMargin))
      for dish <- llm(fake).extract[Dish](List(Part.Text("Which dish?")), "test", "a dish", "me")
      yield assertTrue(
        dish == Dish("Lasagna", true, None),
        fake.asked.head._2.responseFormat.exists(_.isInstanceOf[ResponseFormat.JsonSchema]),
      )
    },
    test("failures come back in the person's terms, with a status to answer with") {
      for
        busy     <- llm(Fake(Left(RateLimitError(ProviderId("anthropic"))))).ask(List(Part.Text("hi")), "test", "x", "me").flip
        declined <- llm(Fake(Left(ContentFilteredError(ProviderId("anthropic"), "refusal", false)))).ask(List(Part.Text("hi")), "test", "x", "me").flip
        cutOff   <- llm(Fake(reply("{\"na", FinishReason.Length))).ask(List(Part.Text("hi")), "test", "x", "me").flip
        nonsense <- llm(Fake(reply("no idea"))).extract[Dish](List(Part.Text("hi")), "test", "x", "me").flip
        badPic   <- llm(Fake(reply("x"))).ask(List(Part.Image("image/tiff", Array[Byte](1))), "test", "x", "me").flip
      yield assertTrue(
        busy.status == 503 && busy.message.startsWith("Claude is busy"),
        declined.status == 422,
        cutOff.status == 502 && cutOff.message.contains("did not finish"),
        nonsense.status == 502,
        badPic.status == 400,
      )
    },
  )
