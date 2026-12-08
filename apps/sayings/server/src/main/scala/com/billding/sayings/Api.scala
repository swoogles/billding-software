package com.billding.sayings

import com.billding.platform.hosting.SignedInUser
import zio.*
import zio.http.*
import zio.json.*

import java.time.{Instant, LocalDate}
import java.util.UUID
import scala.util.Try

/** The page and its API. Anyone signed in gets this far; what they see is decided here, by the
  * families they belong to. Who is asking comes from the gate, never from the request.
  */
final class Api(store: SayingsStore, families: FamilyStore, publicUrl: String):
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
    ZIO.fromOption(SignedInUser.email(request).map(_.toLowerCase)).orElse(refuse(Status.Unauthorized, "not signed in"))

  private def resource(path: String, contentType: MediaType): Response =
    Option(getClass.getClassLoader.getResourceAsStream(s"sayings/$path")) match
      case Some(in) =>
        val bytes = try in.readAllBytes() finally in.close()
        Response(body = Body.fromArray(bytes), headers = Headers(Header.ContentType(contentType)))
      case None => Response.text("Not found").status(Status.NotFound)

  private def uuid(raw: String, what: String) =
    ZIO.fromOption(Try(UUID.fromString(raw)).toOption).orElse(refuse(Status.NotFound, s"no such $what"))

  private def body[A: JsonDecoder](request: Request) =
    request.body.asString.orElse(refuse(Status.BadRequest, "unreadable request"))
      .flatMap(s => ZIO.fromEither(s.fromJson[A]).orElse(refuse(Status.BadRequest, "that request isn't right")))

  /** The signed-in person and a family they belong to: the guard on every family route. */
  private def member(raw: String, request: Request) =
    for
      me <- email(request)
      id <- uuid(raw, "family")
      ok <- families.isMember(id, me)
      _  <- refuse(Status.NotFound, "no such family").unless(ok)
    yield (id, me)

  private def name(raw: String, what: String, max: Int) =
    val n = raw.trim.replaceAll("""\s+""", " ")
    if n.isEmpty then refuse(Status.BadRequest, s"$what can't be blank")
    else if n.length > max then refuse(Status.BadRequest, s"$what is too long (at most $max characters)")
    else ZIO.succeed(n)

  private def birthDate(raw: Option[String]) =
    raw.map(_.trim).filter(_.nonEmpty) match
      case None => ZIO.none
      case Some(d) =>
        Try(LocalDate.parse(d)).toOption match
          case Some(date) if !date.isAfter(LocalDate.now().plusDays(1)) => ZIO.some(date)
          case Some(_) => refuse(Status.BadRequest, "a birthday can't be in the future")
          case None    => refuse(Status.BadRequest, "a birthday must be a date like 2021-06-24")

  private def kids(in: List[NewKid]) =
    ZIO.foreach(in.filter(_.name.trim.nonEmpty))(k => name(k.name, "a kid's name", 40).zip(birthDate(k.birthDate)))

  // ---- Who am I, and which families ----

  private def familyView(f: Family) = store.count(f.id).map(n => FamilyView(f.id.toString, f.name, f.kids.map(kidView), n))

  private def kidView(k: Kid) = KidView(k.id.toString, k.name, k.birthDate.map(_.toString))

  /** People granted Sayings (the family group) who belong to no family join the founding one: how
    * everyone who used Sayings before there were families keeps their place.
    */
  private def me(request: Request) =
    for
      me     <- email(request)
      first  <- families.familiesOf(me)
      mine   <- (first, SignedInUser.isGranted(request)) match
                  case (Nil, true) =>
                    families.founding.flatMap {
                      case Some(f) => families.join(f, me) *> families.familiesOf(me) <*
                                        (ZIO.logInfo("Joined the founding family") @@ ZIOAspect.annotated("stage" -> "sayings-join", "by" -> me))
                      case None    => ZIO.succeed(Nil)
                    }
                  case _ => ZIO.succeed(first)
      views  <- ZIO.foreach(mine)(familyView)
    yield Response.json(Me(me, views, SignedInUser.isGranted(request)).toJson)

  private def createFamily(request: Request) =
    for
      me   <- email(request)
      in   <- body[NewFamily](request)
      _    <- refuse(Status.Forbidden, "Starting a family needs an invite link.").unless(SignedInUser.isGranted(request))
      n    <- name(in.name, "The family's name", 60)
      ks   <- kids(in.kids)
      id   <- families.create(n, ks, me)
      _    <- ZIO.logInfo(s"Family started with ${ks.size} kid(s)") @@ ZIOAspect.annotated("stage" -> "sayings-family", "by" -> me)
      f    <- families.family(id).someOrFail(IllegalStateException("family vanished"))
      view <- familyView(f)
    yield Response.json(view.toJson).status(Status.Created)

  private def renameFamily(raw: String, request: Request) =
    for
      (id, _) <- member(raw, request)
      in      <- body[Rename](request)
      n       <- name(in.name, "The family's name", 60)
      _       <- families.rename(id, n)
    yield Response.ok

  private def addKid(raw: String, request: Request) =
    for
      (id, _) <- member(raw, request)
      in      <- body[NewKid](request)
      n       <- name(in.name, "A kid's name", 40)
      b       <- birthDate(in.birthDate)
      kid     <- families.addKid(id, n, b)
    yield Response.json(KidView(kid.toString, n, b.map(_.toString)).toJson).status(Status.Created)

  private def updateKid(raw: String, rawKid: String, request: Request) =
    for
      (id, _) <- member(raw, request)
      kid     <- uuid(rawKid, "kid")
      in      <- body[NewKid](request)
      n       <- name(in.name, "A kid's name", 40)
      b       <- birthDate(in.birthDate)
      ok      <- families.updateKid(id, kid, n, b)
      _       <- refuse(Status.NotFound, "no such kid").unless(ok)
    yield Response.json(KidView(kid.toString, n, b.map(_.toString)).toJson)

  private def removeKid(raw: String, rawKid: String, request: Request) =
    for
      (id, _) <- member(raw, request)
      kid     <- uuid(rawKid, "kid")
      _       <- families.removeKid(id, kid)
    yield Response.status(Status.NoContent)

  private def members(raw: String, request: Request) =
    for
      (id, me) <- member(raw, request)
      list     <- families.members(id)
    yield Response.json(list.map(m => MemberView(m.email, m.joinedAt.toString, m.email == me)).toJson)

  /** Anyone in a family can remove anyone, themselves included (leaving), but not the last member. */
  private def removeMember(raw: String, who: String, request: Request) =
    for
      (id, me) <- member(raw, request)
      ok       <- families.removeMember(id, who.toLowerCase)
      _        <- refuse(Status.Conflict, "A family needs at least one member.").unless(ok)
      _        <- ZIO.logInfo("Member removed") @@ ZIOAspect.annotated("stage" -> "sayings-member", "by" -> me, "removed" -> who.toLowerCase)
    yield Response.status(Status.NoContent)

  // ---- Invite links ----

  private def inviteView(i: Invite) = InviteView(i.token, i.kind, s"$publicUrl/invite/${i.token}", i.expiresAt.toString)

  private def createInvite(raw: String, request: Request) =
    for
      (id, me) <- member(raw, request)
      in       <- body[InviteKind](request)
      _        <- refuse(Status.BadRequest, "unknown kind of invite").unless(Set("join", "new_family", "share").contains(in.kind))
      invite   <- families.createInvite(in.kind, id, me)
      _        <- ZIO.logInfo(s"Invite link made (${in.kind})") @@ ZIOAspect.annotated("stage" -> "sayings-invite", "by" -> me)
    yield Response.json(inviteView(invite).toJson).status(Status.Created)

  private def pendingInvites(raw: String, request: Request) =
    for
      (id, _) <- member(raw, request)
      list    <- families.pendingInvites(id)
    yield Response.json(list.map(inviteView).toJson)

  private def cancelInvite(raw: String, token: String, request: Request) =
    for
      (id, _) <- member(raw, request)
      _       <- families.cancelInvite(id, token)
    yield Response.status(Status.NoContent)

  /** What an invite link offers, for the page that opens it. */
  private def inviteInfo(token: String, request: Request) =
    for
      me      <- email(request)
      found   <- families.invite(token)
      already <- found.filter(_.kind == "join").fold(ZIO.succeed(false))(i => families.isMember(i.familyId, me))
      status   = found match
                   case None                                      => "missing"
                   case Some(i) if i.usedAt.isDefined             => "used"
                   case Some(i) if i.expiresAt.isBefore(Instant.now) => "expired"
                   case Some(_)                                   => "ok"
    yield Response.json(InviteInfo(found.fold("")(_.kind), found.fold("")(_.familyName), status, already).toJson)

  private def acceptInvite(token: String, request: Request) =
    for
      me     <- email(request)
      in     <- body[Accept](request)
      found  <- families.invite(token).someOrElseZIO(refuse(Status.NotFound, "That invite link isn't valid."))
      result <- found.kind match
                  case "join" =>
                    families.isMember(found.familyId, me).flatMap {
                      case true  => ZIO.some(found.familyId) // already in: nothing to spend
                      case false => families.acceptJoin(token, me)
                    }
                  case "new_family" =>
                    for
                      n  <- name(in.name.getOrElse(""), "The family's name", 60)
                      ks <- kids(in.kids)
                      id <- families.acceptNewFamily(token, me, n, ks)
                    yield id
                  case _ =>
                    for
                      into <- uuid(in.familyId.getOrElse(""), "family")
                      ok   <- families.isMember(into, me)
                      _    <- refuse(Status.Forbidden, "You can only add sharing to a family you're in.").unless(ok)
                      _    <- refuse(Status.BadRequest, "That's your own family.").when(into == found.familyId)
                      id   <- families.acceptShare(token, me, into)
                    yield id.map(_ => into)
      family <- ZIO.fromOption(result).orElse(refuse(Status.Gone, "That invite link has already been used or has expired. Ask for a new one."))
      _      <- ZIO.logInfo(s"Invite accepted (${found.kind})") @@ ZIOAspect.annotated("stage" -> "sayings-invite", "by" -> me)
    yield Response.json(Map("familyId" -> family.toString).toJson)

  // ---- Sharing ----

  private def shares(raw: String, request: Request) =
    for
      (id, _) <- member(raw, request)
      seeing  <- families.seeing(id)
      sharing <- families.sharingWith(id)
      counts  <- ZIO.foreach(seeing)(f => store.count(f.id))
    yield Response.json(
      SharesView(seeing.zip(counts).map((f, n) => RefView(f.id.toString, f.name, n)), sharing.map(f => RefView(f.id.toString, f.name, 0))).toJson
    )

  /** Either side can stop: we stop seeing theirs, or stop sharing ours. */
  private def stopShare(raw: String, direction: String, rawOther: String, request: Request) =
    for
      (id, me) <- member(raw, request)
      other    <- uuid(rawOther, "family")
      _        <- if direction == "seeing" then families.stopShare(other, id) else families.stopShare(id, other)
      _        <- ZIO.logInfo(s"Sharing stopped ($direction)") @@ ZIOAspect.annotated("stage" -> "sayings-share", "by" -> me)
    yield Response.status(Status.NoContent)

  // ---- Sayings ----

  /** Entries as the page shows them: with the kid who said it, and, for another family's, their
    * name and no photos (those stay with their own family).
    */
  private def views(entries: List[Entry], own: UUID, me: String): Task[List[EntryView]] =
    ZIO.foreach(entries.map(_.familyId).distinct)(f => families.family(f)).map(_.flatten.map(f => f.id -> f).toMap).map { fams =>
      entries.map { e =>
        val fam   = fams.get(e.familyId)
        val kid   = e.childId.flatMap(k => fam.flatMap(_.kids.find(_.id == k)))
        val other = e.familyId != own
        EntryView(
          e.id.toString, e.text, e.authorName, e.createdAt.toString,
          if other then Nil else e.photos.map(_.id.toString),
          !other && e.authorEmail.equalsIgnoreCase(me),
          kid.map(_.id.toString), kid.map(_.name), kid.flatMap(_.birthDate).map(_.toString),
          Option.when(other)(fam.fold("another family")(_.name)),
        )
      }
    }

  private def list(raw: String, request: Request) =
    for
      (id, me) <- member(raw, request)
      entries  <- store.all(id)
      out      <- views(entries, id, me)
    yield Response.json(out.toJson)

  /** Another family's list, read-only, while they share with this one. */
  private def theirList(raw: String, rawOther: String, request: Request) =
    for
      (id, me) <- member(raw, request)
      other    <- uuid(rawOther, "family")
      ok       <- families.canSee(id, other)
      _        <- refuse(Status.NotFound, "That family doesn't share with yours.").unless(ok)
      entries  <- store.all(other)
      out      <- views(entries, id, me)
    yield Response.json(out.toJson)

  /** One saying at random, from this family and the families sharing with it. */
  private def random(raw: String, request: Request) =
    for
      (id, me) <- member(raw, request)
      seeing   <- families.seeing(id)
      not       = request.queryParam("not").flatMap(n => Try(UUID.fromString(n)).toOption)
      pick     <- store.random(id :: seeing.map(_.id), not)
      out      <- views(pick.toList, id, me)
    yield out.headOption.fold(Response.json("null"))(v => Response.json(v.toJson))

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

  private def add(raw: String, request: Request) =
    for
      (id, me) <- member(raw, request)
      form     <- request.body.asMultipartForm.orElse(refuse(Status.BadRequest, "expected a form"))
      saying   <- text(form, "text")
      typed    <- text(form, "authorName")
      kidRaw   <- text(form, "kidId")
      photos   <- photosIn(form)
      _        <- refuse(Status.BadRequest, "write something, or add a photo").when(saying.isEmpty && photos.isEmpty)
      _        <- refuse(Status.BadRequest, "that's longer than 5000 characters").when(saying.length > 5000)
      family   <- families.family(id).someOrFail(IllegalStateException("family vanished"))
      kid       = Try(UUID.fromString(kidRaw)).toOption.filter(k => family.kids.exists(_.id == k))
                    .orElse(Option.when(family.kids.size == 1)(family.kids.head.id))
      now      <- Clock.instant
      author    = Option(typed).filter(n => n.nonEmpty && n.length <= 40).getOrElse(nameFrom(me))
      entryId  <- store.add(id, kid, saying, me, author, now, photos)
      entry    <- store.find(entryId).someOrFail(IllegalStateException("entry not found after saving"))
      out      <- views(List(entry), id, me)
      _        <- ZIO.logInfo(s"Saying added with ${photos.size} photo(s)") @@ ZIOAspect.annotated("stage", "sayings-add")
    yield Response.json(out.head.toJson).status(Status.Created)

  /** An entry of this family, or not found. */
  private def ownEntry(familyId: UUID, raw: String) =
    uuid(raw, "entry").flatMap(store.find).flatMap(found => ZIO.fromOption(found.filter(_.familyId == familyId)).orElse(refuse(Status.NotFound, "no such entry")))

  private def addPhotos(raw: String, rawEntry: String, request: Request) =
    for
      (id, me) <- member(raw, request)
      entry    <- ownEntry(id, rawEntry)
      form     <- request.body.asMultipartForm.orElse(refuse(Status.BadRequest, "expected a form"))
      photos   <- photosIn(form)
      _        <- refuse(Status.BadRequest, "add a photo").when(photos.isEmpty)
      _        <- store.addPhotos(entry.id, photos)
      updated  <- store.find(entry.id).someOrFail(IllegalStateException("entry vanished"))
      out      <- views(List(updated), id, me)
    yield Response.json(out.head.toJson)

  /** Only whoever wrote an entry can delete it. */
  private def delete(raw: String, rawEntry: String, request: Request) =
    for
      (id, me) <- member(raw, request)
      entry    <- ownEntry(id, rawEntry)
      _        <- refuse(Status.Forbidden, "only whoever wrote it can delete it").unless(entry.authorEmail.equalsIgnoreCase(me))
      _        <- store.delete(entry.id)
    yield Response.status(Status.NoContent)

  /** Photos are for their own family only. */
  private def photo(raw: String, request: Request) =
    for
      me    <- email(request)
      id    <- uuid(raw, "photo")
      found <- store.photo(id).someOrElseZIO(refuse(Status.NotFound, "no such photo"))
      ok    <- families.isMember(found._3, me)
      _     <- refuse(Status.NotFound, "no such photo").unless(ok)
    yield Response(
      body = Body.fromArray(found._2),
      headers = Headers(
        Header.ContentType(MediaType.forContentType(found._1).getOrElse(MediaType.image.jpeg)),
        // A photo never changes once saved (its id is new each time), so the browser keeps it.
        Header.Custom("Cache-Control", "private, max-age=31536000, immutable"),
      ),
    )

  private val page = handler(resource("index.html", MediaType.text.html))

  val routes: Routes[Any, Response] = Routes(
    Method.GET / ""                                   -> page,
    Method.GET / "invite" / string("token")           -> handler((_: String, _: Request) => resource("index.html", MediaType.text.html)),
    Method.GET / "client.js"                          -> handler(resource("client.js", MediaType.application.javascript)),
    Method.GET / "api" / "me"                         -> handler((r: Request) => handle("sayings-me")(me(r))),
    Method.POST / "api" / "families"                  -> handler((r: Request) => handle("sayings-family")(createFamily(r))),
    Method.PUT / "api" / "families" / string("f")     -> handler((f: String, r: Request) => handle("sayings-family")(renameFamily(f, r))),
    Method.POST / "api" / "families" / string("f") / "kids" -> handler((f: String, r: Request) => handle("sayings-kids")(addKid(f, r))),
    Method.PUT / "api" / "families" / string("f") / "kids" / string("k") ->
      handler((f: String, k: String, r: Request) => handle("sayings-kids")(updateKid(f, k, r))),
    Method.DELETE / "api" / "families" / string("f") / "kids" / string("k") ->
      handler((f: String, k: String, r: Request) => handle("sayings-kids")(removeKid(f, k, r))),
    Method.GET / "api" / "families" / string("f") / "members" -> handler((f: String, r: Request) => handle("sayings-members")(members(f, r))),
    Method.DELETE / "api" / "families" / string("f") / "members" / string("m") ->
      handler((f: String, m: String, r: Request) => handle("sayings-members")(removeMember(f, m, r))),
    Method.POST / "api" / "families" / string("f") / "invites" -> handler((f: String, r: Request) => handle("sayings-invite")(createInvite(f, r))),
    Method.GET / "api" / "families" / string("f") / "invites"  -> handler((f: String, r: Request) => handle("sayings-invite")(pendingInvites(f, r))),
    Method.DELETE / "api" / "families" / string("f") / "invites" / string("t") ->
      handler((f: String, t: String, r: Request) => handle("sayings-invite")(cancelInvite(f, t, r))),
    Method.GET / "api" / "invites" / string("t")               -> handler((t: String, r: Request) => handle("sayings-invite")(inviteInfo(t, r))),
    Method.POST / "api" / "invites" / string("t") / "accept"   -> handler((t: String, r: Request) => handle("sayings-invite")(acceptInvite(t, r))),
    Method.GET / "api" / "families" / string("f") / "shares"   -> handler((f: String, r: Request) => handle("sayings-share")(shares(f, r))),
    Method.DELETE / "api" / "families" / string("f") / "shares" / string("d") / string("o") ->
      handler((f: String, d: String, o: String, r: Request) => handle("sayings-share")(stopShare(f, d, o, r))),
    Method.GET / "api" / "families" / string("f") / "entries"  -> handler((f: String, r: Request) => handle("sayings-list")(list(f, r))),
    Method.GET / "api" / "families" / string("f") / "random"   -> handler((f: String, r: Request) => handle("sayings-random")(random(f, r))),
    Method.GET / "api" / "families" / string("f") / "seeing" / string("o") / "entries" ->
      handler((f: String, o: String, r: Request) => handle("sayings-list")(theirList(f, o, r))),
    Method.POST / "api" / "families" / string("f") / "entries" -> handler((f: String, r: Request) => handle("sayings-add")(add(f, r))),
    Method.POST / "api" / "families" / string("f") / "entries" / string("e") / "photos" ->
      handler((f: String, e: String, r: Request) => handle("sayings-photos")(addPhotos(f, e, r))),
    Method.DELETE / "api" / "families" / string("f") / "entries" / string("e") ->
      handler((f: String, e: String, r: Request) => handle("sayings-delete")(delete(f, e, r))),
    Method.GET / "photos" / string("id")                       -> handler((id: String, r: Request) => handle("sayings-photo")(photo(id, r))),
  )

object Api:
  val MaxPhotoBytes: Int = 9 * 1024 * 1024

  final case class KidView(id: String, name: String, birthDate: Option[String]) derives JsonCodec
  final case class FamilyView(id: String, name: String, kids: List[KidView], count: Int) derives JsonCodec
  final case class Me(email: String, families: List[FamilyView], canStartFamily: Boolean) derives JsonCodec
  final case class EntryView(
    id: String, text: String, authorName: String, createdAt: String, photos: List[String], mine: Boolean,
    kidId: Option[String], kidName: Option[String], kidBirthDate: Option[String], fromFamily: Option[String],
  ) derives JsonCodec
  final case class MemberView(email: String, joinedAt: String, me: Boolean) derives JsonCodec
  final case class InviteView(token: String, kind: String, url: String, expiresAt: String) derives JsonCodec
  final case class InviteInfo(kind: String, familyName: String, status: String, alreadyMember: Boolean) derives JsonCodec
  final case class RefView(id: String, name: String, count: Int) derives JsonCodec
  final case class SharesView(seeing: List[RefView], sharingWith: List[RefView]) derives JsonCodec

  final case class NewKid(name: String, birthDate: Option[String] = None) derives JsonCodec
  final case class NewFamily(name: String, kids: List[NewKid] = Nil) derives JsonCodec
  final case class Rename(name: String) derives JsonCodec
  final case class InviteKind(kind: String) derives JsonCodec
  final case class Accept(familyId: Option[String] = None, name: Option[String] = None, kids: List[NewKid] = Nil) derives JsonCodec

  /** A first name from an email: "jane.doe@…" is "Jane", "bill@…" is "Bill". */
  def nameFrom(email: String): String =
    email.takeWhile(c => c != '@' && c != '.' && c != '+').capitalize
