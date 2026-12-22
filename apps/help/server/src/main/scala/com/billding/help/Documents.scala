package com.billding.help

import com.billding.platform.text.*
import com.billding.platform.hosting.Requests.refuse
import java.util.{Base64, UUID}
import org.apache.pdfbox.Loader
import org.apache.pdfbox.text.PDFTextStripper
import scala.util.Using
import zio.*
import zio.http.Status

object Documents:
  private def invalid = refuse(Status.BadRequest, "Choose an unlocked PDF up to 5 MB and 100 pages.")

  def parse(upload: Upload): Task[(Document, Array[Byte], List[String])] =
    for
      bytes <- ZIO.attempt(Base64.getDecoder.decode(upload.base64)).orElse(invalid)
      name = upload.name.trim
      _ <- invalid.when(name.isEmpty || name.length > 160)
      passages <- excerpts(bytes)
    yield (Document(UUID.randomUUID().toString, name), bytes, passages)

  /** Extract locally. Only a passage the owner chooses becomes a card. */
  def excerpts(bytes: Array[Byte]): Task[List[String]] =
    ZIO.attemptBlocking {
      require(bytes.length <= 5 * 1024 * 1024 && bytes.startsWith("%PDF-".getBytes))
      Using.resource(Loader.loadPDF(bytes)) { pdf =>
        require(!pdf.isEncrypted && pdf.getNumberOfPages > 0 && pdf.getNumberOfPages <= 100)
        val stripper = PDFTextStripper()
        stripper.setEndPage(10)
        stripper.getText(pdf).split("""(?<=[.!?])\s+|\R\s*\R""").iterator
          .map(_.squished)
          .filter(s => s.length >= 12 && s.length <= 220).distinct.take(24).toList
      }
    }.orElse(invalid)
