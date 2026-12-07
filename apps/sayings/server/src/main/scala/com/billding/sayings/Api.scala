package com.billding.sayings

import com.billding.platform.hosting.SignedInUser
import zio.*
import zio.http.*
import zio.json.*

import java.util.UUID

/** The page and its API. Only family gets this far (the gate checks), and who is writing comes
  * from the gate, never from the request.
  */
final class Api(store: SayingsStore, birthDate: Option[java.time.LocalDate] = None, childName: Option[String] = None):
  import Api.*

  /** Ends a request early with this response. */
  private final case class Refused(response: Response) extends Exception(null, null, false, false)

  private def refuse(status: Status, error: String) =
    ZIO.fail(Refused(Response.json(Map("error" -> error).toJson).status(status)))

  private def handle(stage: String)(effect: ZIO[Any, Throwable, Response]): UIO[Response] =
    effect.catchAll {
      case Refused(response) => ZIO.succeed(response)
      case e =>
        (ZIO.logErrorCause(s"Sayings request failed: ${e.getMessage}", Cause.fail(e)) @@ ZIOAspect.annotated("stage", stage))
          .as(Response.json(Map("error" -> "something went wrong").toJson).status(Status.InternalServerError))
    }

  private def email(request: Request) =
    ZIO.fromOption(SignedInUser.email(request)).orElse(refuse(Status.Unauthorized, "not signed in"))

  private def resource(path: String, contentType: MediaType): Response =
    Option(getClass.getClassLoader.getResourceAsStream(s"sayings/$path")) match
      case Some(in) =>
        val bytes = try in.readAllBytes() finally in.close()
        Response(body = Body.fromArray(bytes), headers = Headers(Header.ContentType(contentType)))
      case None => Response.text("Not found").status(Status.NotFound)

  private def view(e: Entry, me: String) =
    EntryView(e.id.toString, e.text, e.authorName, e.createdAt.toString, e.photos.map(_.id.toString), e.authorEmail == me)

  /** What the landing page needs: how many sayings there are, and her birthday for ages. */
  private def about(request: Request) =
    for
      _       <- email(request)
      entries <- store.all
    yield Response.json(About(entries.size, birthDate.map(_.toString), SayingsApp.titleFor(childName)).toJson)

  /** One saying at random, other than `not` when there's a choice: the landing page's surprise. */
  private def random(request: Request) =
    for
      me      <- email(request)
      entries <- store.all
      not      = request.queryParam("not")
      pool     = entries.filterNot(e => not.contains(e.id.toString)) match
                   case Nil  => entries
                   case some => some
      pick    <- ZIO.randomWith(_.nextIntBounded(pool.size.max(1)))
    yield pool.lift(pick).fold(Response.json("null"))(e => Response.json(view(e, me).toJson))

  private def list(request: Request) =
    for
      me      <- email(request)
      entries <- store.all
    yield Response.json(entries.map(view(_, me)).toJson)

  /** The photos in a multipart form: every file field named `photo`. */
  private def photosIn(form: Form) =
    ZIO.foreach(form.formData.toList.filter(_.name == "photo")) { field =>
      val contentType = field.contentType.fullType
      for
        _     <- refuse(Status.BadRequest, "photos must be images").unless(contentType.startsWith("image/"))
        bytes <- field.asChunk.map(_.toArray)
        _     <- refuse(Status.BadRequest, "each photo must be under 9 MB").when(bytes.length > MaxPhotoBytes)
      yield NewPhoto(contentType, bytes)
    }.map(_.filter(_.bytes.nonEmpty))

  private def text(form: Form, name: String) =
    form.get(name).fold(ZIO.succeed(""))(_.asChunk.map(c => new String(c.toArray, "UTF-8").trim))

  private def add(request: Request) =
    for
      me     <- email(request)
      form   <- request.body.asMultipartForm.orElse(refuse(Status.BadRequest, "expected a form"))
      saying <- text(form, "text")
      typed  <- text(form, "authorName")
      photos <- photosIn(form)
      _      <- refuse(Status.BadRequest, "write something, or add a photo").when(saying.isEmpty && photos.isEmpty)
      _      <- refuse(Status.BadRequest, "that's longer than 5000 characters").when(saying.length > 5000)
      now    <- Clock.instant
      name    = Option(typed).filter(n => n.nonEmpty && n.length <= 40).getOrElse(nameFrom(me))
      id     <- store.add(saying, me, name, now, photos).someOrFail(IllegalStateException("entry not saved"))
      entry  <- store.find(id).someOrFail(IllegalStateException("entry not found after saving"))
      _      <- ZIO.logInfo(s"Saying added with ${photos.size} photo(s)") @@ ZIOAspect.annotated("stage", "sayings-add")
    yield Response.json(view(entry, me).toJson).status(Status.Created)

  private def entryId(raw: String) =
    ZIO.fromOption(scala.util.Try(UUID.fromString(raw)).toOption).orElse(refuse(Status.NotFound, "no such entry"))

  /** Photos for an existing entry, e.g. ones that were only in the old email thread. */
  private def addPhotos(raw: String, request: Request) =
    for
      me     <- email(request)
      id     <- entryId(raw)
      _      <- store.find(id).someOrElseZIO(refuse(Status.NotFound, "no such entry"))
      form   <- request.body.asMultipartForm.orElse(refuse(Status.BadRequest, "expected a form"))
      photos <- photosIn(form)
      _      <- refuse(Status.BadRequest, "add a photo").when(photos.isEmpty)
      _      <- store.addPhotos(id, photos)
      entry  <- store.find(id).someOrFail(IllegalStateException("entry vanished"))
    yield Response.json(view(entry, me).toJson)

  /** Only whoever wrote an entry can delete it. */
  private def delete(raw: String, request: Request) =
    for
      me    <- email(request)
      id    <- entryId(raw)
      entry <- store.find(id).someOrElseZIO(refuse(Status.NotFound, "no such entry"))
      _     <- refuse(Status.Forbidden, "only whoever wrote it can delete it").unless(entry.authorEmail == me)
      _     <- store.delete(id)
    yield Response.status(Status.NoContent)

  private def photo(raw: String) =
    for
      id    <- entryId(raw)
      found <- store.photo(id).someOrElseZIO(refuse(Status.NotFound, "no such photo"))
    yield Response(
      body = Body.fromArray(found._2),
      headers = Headers(
        Header.ContentType(MediaType.forContentType(found._1).getOrElse(MediaType.image.jpeg)),
        // A photo never changes once saved (its id is new each time), so the browser keeps it.
        Header.Custom("Cache-Control", "private, max-age=31536000, immutable"),
      ),
    )

  val routes: Routes[Any, Response] = Routes(
    Method.GET / ""                                         -> handler(resource("index.html", MediaType.text.html)),
    Method.GET / "client.js"                                -> handler(resource("client.js", MediaType.application.javascript)),
    Method.GET / "api" / "about"                            -> handler((r: Request) => handle("sayings-about")(about(r))),
    Method.GET / "api" / "entries" / "random"               -> handler((r: Request) => handle("sayings-random")(random(r))),
    Method.GET / "api" / "entries"                          -> handler((r: Request) => handle("sayings-list")(list(r))),
    Method.POST / "api" / "entries"                         -> handler((r: Request) => handle("sayings-add")(add(r))),
    Method.POST / "api" / "entries" / string("id") / "photos" -> handler((id: String, r: Request) => handle("sayings-photos")(addPhotos(id, r))),
    Method.DELETE / "api" / "entries" / string("id")        -> handler((id: String, r: Request) => handle("sayings-delete")(delete(id, r))),
    Method.GET / "photos" / string("id")                    -> handler((id: String, _: Request) => handle("sayings-photo")(photo(id))),
  )

object Api:
  val MaxPhotoBytes: Int = 9 * 1024 * 1024

  final case class About(count: Int, birthDate: Option[String], title: String) derives JsonEncoder

  final case class EntryView(id: String, text: String, authorName: String, createdAt: String, photos: List[String], mine: Boolean)
      derives JsonEncoder

  /** A first name from an email: "jane.doe@…" is "Jane", "bill@…" is "Bill". */
  def nameFrom(email: String): String =
    email.takeWhile(c => c != '@' && c != '.' && c != '+').capitalize
