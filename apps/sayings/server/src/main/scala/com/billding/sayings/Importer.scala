package com.billding.sayings

import zio.*
import zio.json.*

import java.nio.file.{Files, Path}
import java.time.Instant

/** One entry to import, e.g. from the old email thread. `photos` are file names in the same folder. */
final case class ImportedEntry(
  source: String,
  authorEmail: String,
  authorName: String,
  createdAt: Instant,
  text: String,
  photos: List[String],
) derives JsonDecoder

/** Imports `<SAYINGS_DIR>/import/entries.json` (and the photos beside it) at startup, if present.
  * Entries carry a `source`, so running it again adds nothing twice. The data never goes in the
  * repo: it is copied onto the server's volume, imported, and the file renamed to `.done`.
  */
object Importer:
  def run(store: SayingsStore, dir: Path): Task[Unit] =
    val folder = dir.resolve("import")
    val file   = folder.resolve("entries.json")
    ZIO.attemptBlocking(Files.exists(file)).flatMap {
      case false => ZIO.unit
      case true =>
        for
          json    <- ZIO.attemptBlocking(Files.readString(file))
          entries <- ZIO.fromEither(json.fromJson[List[ImportedEntry]]).mapError(e => IllegalArgumentException(s"entries.json: $e"))
          added   <- ZIO.foreach(entries) { e =>
                       for
                         photos <- ZIO.foreach(e.photos) { name =>
                                     val p = folder.resolve(name).normalize()
                                     ZIO.attemptBlocking(
                                       Option.when(p.startsWith(folder) && Files.exists(p))(NewPhoto(contentTypeOf(name), Files.readAllBytes(p)))
                                     ).tap(found => ZIO.when(found.isEmpty)(
                                       ZIO.logWarning(s"Import: photo $name for ${e.source} is missing") @@ ZIOAspect.annotated("stage", "sayings-import")
                                     ))
                                   }
                         id     <- store.add(e.text, e.authorEmail, e.authorName, e.createdAt, photos.flatten, Some(e.source))
                       yield id.isDefined
                     }
          _       <- ZIO.attemptBlocking(Files.move(file, folder.resolve(s"entries.json.done-${java.lang.System.currentTimeMillis()}")))
          _       <- ZIO.logInfo(s"Imported ${added.count(identity)} of ${entries.size} entries (the rest were already there)")
                       @@ ZIOAspect.annotated("stage", "sayings-import")
        yield ()
    }.tapErrorCause(cause => ZIO.logErrorCause("Import failed; the app starts without it", cause) @@ ZIOAspect.annotated("stage", "sayings-import"))
      .ignore

  def contentTypeOf(name: String): String = name.toLowerCase match
    case n if n.endsWith(".png")  => "image/png"
    case n if n.endsWith(".gif")  => "image/gif"
    case n if n.endsWith(".webp") => "image/webp"
    case n if n.endsWith(".heic") => "image/heic"
    case _                        => "image/jpeg"
