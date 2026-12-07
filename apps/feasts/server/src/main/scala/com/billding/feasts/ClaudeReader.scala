package com.billding.feasts

import com.anthropic.models.messages.{Base64ImageSource, Base64PdfSource, ContentBlockParam, DocumentBlockParam, ImageBlockParam}
import com.billding.platform.claude.{Claude, ClaudeError}
import zio.*

/** A photo of a recipe page (shrunk on the phone) or a PDF of the recipe, base64. */
final case class RecipePhoto(mediaType: String, data: String)

/** Hands recipe photos or a page to Claude and returns its reply, which the phone reads with
  * RecipeImport.parse, exactly as it reads a reply pasted from the Claude app.
  */
final class ClaudeReader(claude: Claude):
  import ClaudeReader.*

  def readPhotos(photos: List[RecipePhoto], by: String): IO[ClaudeError, String] =
    val bad = photos.isEmpty || photos.size > MaxPhotos ||
      photos.exists(p => !(MediaTypes.contains(p.mediaType) || p.mediaType == Pdf) || p.data.isEmpty)
    if bad then ZIO.fail(ClaudeError(400, s"Send a link, or between 1 and $MaxPhotos photos or PDFs."))
    else
      val pages = photos.map { p =>
        if p.mediaType == Pdf then
          ContentBlockParam.ofDocument(DocumentBlockParam.builder().source(Base64PdfSource.builder().data(p.data).build()).build())
        else
          ContentBlockParam.ofImage(
            ImageBlockParam.builder()
              .source(Base64ImageSource.builder().mediaType(MediaTypes(p.mediaType)).data(p.data).build())
              .build()
          )
      }
      val pdfs = photos.count(_.mediaType == Pdf)
      claude.ask(pages :+ Claude.text(RecipeImport.PhotoPrompt), "feasts-import", s"${photos.size - pdfs} recipe photo(s), $pdfs PDF(s)", by)

  def readPage(page: RecipePageText, by: String): IO[ClaudeError, String] =
    val prompt = s"${RecipeImport.PagePrompt}\n\nPage address: ${page.url}\n\n<page>\n${page.content}\n</page>"
    claude.ask(List(Claude.text(prompt)), "feasts-import", s"recipe link to ${page.host} (${page.source}, ${page.content.length} chars)", by)
      .flatMap(reply =>
        RecipeImport.unavailable(reply).fold(ZIO.succeed(reply))(why => ZIO.fail(ClaudeError(422, RecipePage.unavailableMessage(page.host, why))))
      )

object ClaudeReader:
  val MaxPhotos = 6
  val Pdf       = "application/pdf"

  private val MediaTypes = Map(
    "image/jpeg" -> Base64ImageSource.MediaType.IMAGE_JPEG,
    "image/png"  -> Base64ImageSource.MediaType.IMAGE_PNG,
    "image/webp" -> Base64ImageSource.MediaType.IMAGE_WEBP,
    "image/gif"  -> Base64ImageSource.MediaType.IMAGE_GIF,
  )
