package com.billding.feasts

import com.billding.platform.llm.{Llm, LlmError, Part}
import zio.*
import zio.json.*

import java.util.Base64
import scala.util.Try

/** A photo of a recipe page (shrunk on the phone) or a PDF of the recipe, base64. */
final case class RecipePhoto(mediaType: String, data: String) derives JsonDecoder

/** Hands recipe photos or a page to the LLM and returns its reply, which the phone reads with
  * RecipeImport.parse, exactly as it reads a reply pasted from the Claude app.
  */
final class RecipeReader(llm: Llm):
  import RecipeReader.*

  def readPhotos(photos: List[RecipePhoto], by: String): IO[LlmError, String] =
    val decoded = photos.map(p => Try(Base64.getDecoder.decode(p.data)).toOption.filter(_.nonEmpty).map(p.mediaType -> _))
    val bad = photos.isEmpty || photos.size > MaxPhotos || decoded.exists(_.isEmpty) ||
      photos.exists(p => !(MediaTypes.contains(p.mediaType) || p.mediaType == Pdf))
    if bad then ZIO.fail(LlmError(400, s"Send a link, or between 1 and $MaxPhotos photos or PDFs."))
    else
      val pages = decoded.flatten.map((mediaType, bytes) => if mediaType == Pdf then Part.Pdf(bytes) else Part.Image(mediaType, bytes))
      val pdfs  = photos.count(_.mediaType == Pdf)
      llm.ask(pages :+ Part.Text(RecipeImport.PhotoPrompt), "feasts-import", s"${photos.size - pdfs} recipe photo(s), $pdfs PDF(s)", by)

  def readPage(page: RecipePageText, by: String): IO[LlmError, String] =
    val prompt = s"${RecipeImport.PagePrompt}\n\nPage address: ${page.url}\n\n<page>\n${page.content}\n</page>"
    llm.ask(List(Part.Text(prompt)), "feasts-import", s"recipe link to ${page.host} (${page.source}, ${page.content.length} chars)", by)
      .flatMap(reply =>
        RecipeImport.unavailable(reply).fold(ZIO.succeed(reply))(why => ZIO.fail(LlmError(422, RecipePage.unavailableMessage(page.host, why))))
      )

object RecipeReader:
  val MaxPhotos = 6
  val Pdf       = "application/pdf"

  private val MediaTypes = Set("image/jpeg", "image/png", "image/webp", "image/gif")
