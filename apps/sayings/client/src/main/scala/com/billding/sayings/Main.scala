package com.billding.sayings

import com.billding.platform.client.Storage

import com.billding.platform.client.{AppBar, Dialog, Http, Page, Pwa, Router}
import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom
import zio.json.*

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.{Future, Promise}
import scala.scalajs.js
import scala.scalajs.js.Thenable.Implicits.*
import scala.util.Try

/** Kids' sayings, for any family: write one down, read them back, and manage the family. */
object Main:

  // ---- What the server sends ----

  final case class Kid(id: String, name: String, birthDate: Option[String]) derives JsonCodec
  final case class Family(id: String, name: String, kids: List[Kid], count: Int) derives JsonCodec
  final case class Me(email: String, families: List[Family], canStartFamily: Boolean) derives JsonCodec
  final case class Saying(
    id: String, text: String, authorName: String, createdAt: String, photos: List[String], mine: Boolean,
    kidId: Option[String], kidName: Option[String], kidBirthDate: Option[String], fromFamily: Option[String],
  ) derives JsonCodec
  final case class Member(email: String, joinedAt: String, me: Boolean) derives JsonCodec
  final case class Invite(token: String, kind: String, url: String, expiresAt: String) derives JsonCodec
  final case class InviteInfo(kind: String, familyName: String, status: String, alreadyMember: Boolean) derives JsonCodec
  final case class Ref(id: String, name: String, count: Int) derives JsonCodec
  final case class Shares(seeing: List[Ref], sharingWith: List[Ref]) derives JsonCodec
  final case class NewKid(name: String, birthDate: Option[String]) derives JsonCodec

  // ---- Where we are ----

  enum View:
    case Home, All, Settings
    case Theirs(familyId: String)
    case Invited(token: String)

  private def viewOf(): View =
    // An old link (#all, #settings, #family/<id>) still lands; main() rewrites it to the path.
    val hash = dom.window.location.hash.stripPrefix("#").split("/").toList.filter(_.nonEmpty)
    (if hash.nonEmpty then hash else Router.segments()) match
      case List("invite", token) => View.Invited(token)
      case List("all")           => View.All
      case List("settings")      => View.Settings
      case List("family", id)    => View.Theirs(id)
      case _                     => View.Home

  private val router = Router[View](viewOf, {
    case View.Home          => "/"
    case View.All           => "/all"
    case View.Settings      => "/settings"
    case View.Theirs(id)    => s"/family/${Router.encode(id)}"
    case View.Invited(t)    => s"/invite/${Router.encode(t)}"
  }, onChange = (_, to) => if to == View.All then loadAll())

  private def view = router

  private def goHome(): Unit = router.go(View.Home)

  // ---- State ----

  private val NameKey    = "sayings.authorName"
  private val FamilyKey  = "sayings.family"
  private def kidKey(f: String) = s"sayings.kid.$f"

  private val me        = Var(Option.empty[Me])
  private val familyId  = Var(Storage.get(FamilyKey))
  private val family: Signal[Option[Family]] =
    me.signal.combineWith(familyId.signal).map((m, id) => m.flatMap(m => id.flatMap(i => m.families.find(_.id == i)).orElse(m.families.headOption)))
  private def current: Option[Family] =
    me.now().flatMap(m => familyId.now().flatMap(i => m.families.find(_.id == i)).orElse(m.families.headOption))

  private val sayings   = Var(List.empty[Saying])
  private val loading   = Var(false)
  private var loadedFor = Option.empty[String]
  private val random    = Var(Option.empty[Saying])
  private val justSaved = Var(Option.empty[Saying])
  private val error     = Var(Option.empty[String])
  private val draft     = Var("")
  private val files     = Var(List.empty[dom.File])
  private val saving    = Var(false)
  private val search    = Var("")
  private val name      = Var(Storage.get(NameKey).getOrElse(""))
  private val kidChoice = Var(Option.empty[String])
  // Bumped to clear the file input after a save (its value can't be bound).
  private val fileInputKey = Var(0)

  def main(args: Array[String]): Unit =
    if dom.window.location.hash.length > 1 then router.go(viewOf(), replace = true)
    if router.now() == View.All then loadAll()
    loadMe()
    Pwa.Offline.register()
    Page.render(app)

  // ---- Talking to the server ----

  private def failure(response: dom.Response): Future[Nothing] =
    response.text().toFuture.recover(_ => "").flatMap { text =>
      val message = text.fromJson[Map[String, String]].toOption.flatMap(_.get("error")).getOrElse(s"error ${response.status}")
      Future.failed(Exception(message.capitalize))
    }

  private def request(method: dom.HttpMethod, url: String, json: Option[String] = None): Future[String] =
    val init = new dom.RequestInit {}
    init.method = method
    json.foreach { j =>
      init.headers = js.Dictionary("Content-Type" -> "application/json")
      init.body = j
    }
    dom.fetch(url, init).toFuture.flatMap(r => if r.ok then r.text().toFuture else failure(r))

  private def get[A: JsonDecoder](url: String): Future[A] =
    request(dom.HttpMethod.GET, url).flatMap(t => Http.read[A](t).fold(e => Future.failed(Exception(e)), Future.successful))

  private def fam(path: String): Option[String] = current.map(f => s"/api/families/${f.id}$path")

  private def loadMe(andThen: () => Unit = () => ()): Unit =
    get[Me]("/api/me").onComplete(_.fold(
      e => error.set(Some(s"Couldn't load your families: ${e.getMessage}")),
      m => {
        me.set(Some(m))
        if !familyId.now().exists(id => m.families.exists(_.id == id)) then familyId.set(m.families.headOption.map(_.id))
        onFamilyChanged()
        andThen()
      },
    ))

  private def chooseFamily(id: String): Unit =
    familyId.set(Some(id))
    Storage.set(FamilyKey, id)
    onFamilyChanged()

  private def onFamilyChanged(): Unit =
    random.set(None)
    justSaved.set(None)
    sayings.set(Nil)
    loadedFor = None
    current.foreach { f =>
      dom.document.title = titleOf(f)
      kidChoice.set(Storage.get(kidKey(f.id)).filter(k => f.kids.exists(_.id == k)))
      loadRandom()
      if view.now() == View.All then loadAll()
    }

  private def loadRandom(): Unit =
    fam("/random" + random.now().fold("")(s => s"?not=${s.id}")).foreach(url =>
      request(dom.HttpMethod.GET, url).onComplete(_.fold(
        e => error.set(Some(s"Couldn't load a saying: ${e.getMessage}")),
        t => Http.read[Saying](t).fold(e => error.set(Some(e)), s => random.set(Some(s))),
      ))
    )

  private def loadAll(): Unit =
    current.filterNot(f => loadedFor.contains(f.id)).foreach { f =>
      loading.set(true)
      get[List[Saying]](s"/api/families/${f.id}/entries").onComplete { result =>
        loading.set(false)
        result.fold(e => error.set(Some(s"Couldn't load the sayings: ${e.getMessage}")), all => { loadedFor = Some(f.id); sayings.set(all) })
      }
    }

  /** Phone photos are big: shrink each to at most 2000 pixels on its longest side, as a JPEG. */
  private def shrink(file: dom.File): Future[dom.Blob] =
    val done = Promise[dom.Blob]()
    val img  = dom.document.createElement("img").asInstanceOf[dom.HTMLImageElement]
    val url  = dom.URL.createObjectURL(file)
    img.onload = _ =>
      dom.URL.revokeObjectURL(url)
      val scale  = math.min(1.0, 2000.0 / math.max(img.naturalWidth, img.naturalHeight))
      val canvas = dom.document.createElement("canvas").asInstanceOf[dom.HTMLCanvasElement]
      canvas.width = (img.naturalWidth * scale).round.toInt
      canvas.height = (img.naturalHeight * scale).round.toInt
      canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D].drawImage(img, 0, 0, canvas.width, canvas.height)
      canvas.asInstanceOf[js.Dynamic].toBlob((blob: dom.Blob) => done.success(Option(blob).getOrElse(file)), "image/jpeg", 0.85)
    // A format the browser can't draw (e.g. HEIC on some phones): send it as it is.
    img.addEventListener("error", (_: dom.Event) => { dom.URL.revokeObjectURL(url); done.trySuccess(file); () })
    img.src = url
    done.future

  private def withPhotos(form: dom.FormData, chosen: List[dom.File]): Future[dom.FormData] =
    Future.traverse(chosen)(shrink).map { blobs =>
      blobs.zipWithIndex.foreach((b, i) => form.append("photo", b, s"photo-$i.jpg"))
      form
    }

  private def postForm(url: String, form: dom.FormData): Future[String] =
    val init = new dom.RequestInit {}
    init.method = dom.HttpMethod.POST
    init.body = form
    dom.fetch(url, init).toFuture.flatMap(r => if r.ok then r.text().toFuture else failure(r))

  private def save(): Unit =
    val text = draft.now().trim
    for f <- current if text.nonEmpty || files.now().nonEmpty do
      saving.set(true)
      error.set(None)
      val form = dom.FormData()
      form.append("text", text)
      form.append("authorName", name.now().trim)
      kidChoice.now().foreach(k => form.append("kidId", k))
      withPhotos(form, files.now())
        .flatMap(postForm(s"/api/families/${f.id}/entries", _))
        .onComplete { result =>
          saving.set(false)
          result.fold(
            e => error.set(Some(s"Not saved: ${e.getMessage}")),
            created => created.fromJson[Saying].foreach { saying =>
              if loadedFor.contains(f.id) then sayings.update(saying :: _)
              justSaved.set(Some(saying))
              bumpCount(f.id, 1)
              draft.set("")
              files.set(Nil)
              fileInputKey.update(_ + 1)
            },
          )
        }

  private def bumpCount(id: String, by: Int): Unit =
    me.update(_.map(m => m.copy(families = m.families.map(f => if f.id == id then f.copy(count = f.count + by) else f))))

  private def replace(u: Saying): Unit =
    def swap(o: Option[Saying]) = o.map(s => if s.id == u.id then u else s)
    sayings.update(_.map(s => if s.id == u.id then u else s)); random.update(swap); justSaved.update(swap)

  private def addPhotos(saying: Saying, chosen: List[dom.File]): Unit =
    for f <- current if chosen.nonEmpty do
      withPhotos(dom.FormData(), chosen)
        .flatMap(postForm(s"/api/families/${f.id}/entries/${saying.id}/photos", _))
        .onComplete(_.fold(e => error.set(Some(s"Photo not added: ${e.getMessage}")), t => t.fromJson[Saying].foreach(replace)))

  private def delete(saying: Saying): Unit =
    for f <- current do
      Dialog.confirm("Delete this saying? This can't be undone.", yes = "Delete", danger = true):
        request(dom.HttpMethod.DELETE, s"/api/families/${f.id}/entries/${saying.id}")
          .onComplete(_.fold(e => error.set(Some(s"Not deleted: ${e.getMessage}")), _ => {
            sayings.update(_.filterNot(_.id == saying.id))
            bumpCount(f.id, -1)
            if random.now().exists(_.id == saying.id) then loadRandom()
            if justSaved.now().exists(_.id == saying.id) then justSaved.set(None)
          }))

  private def rename(): Unit =
    Option(dom.window.prompt("Your name, shown on what you write:", name.now())).map(_.trim).filter(_.nonEmpty).foreach { n =>
      Storage.set(NameKey, n)
      name.set(n)
    }

  // ---- Words ----

  /** "Morgan's sayings", "Morgan & Ellie's sayings", or the family's name for more kids or none. */
  private def titleOf(f: Family): String = f.kids.map(_.name) match
    case List(a)    => s"$a's sayings"
    case List(a, b) => s"$a & $b's sayings"
    case _          => f.name

  private def when(iso: String): String =
    new js.Date(iso).asInstanceOf[js.Dynamic]
      .toLocaleString(js.undefined, js.Dynamic.literal(dateStyle = "medium", timeStyle = "short")).asInstanceOf[String]

  /** How old they were on that date: "2 years, 4 months old", or "5 months old" before their first. */
  private def ageOn(iso: String, bornIso: String): String =
    val born   = new js.Date(s"${bornIso}T00:00:00")
    val d      = new js.Date(iso)
    var months = (d.getFullYear() - born.getFullYear()) * 12 + (d.getMonth() - born.getMonth())
    if d.getDate() < born.getDate() then months -= 1
    val (y, m) = (months.toInt / 12, months.toInt % 12)
    def plural(n: Int, unit: String) = s"$n $unit${if n == 1 then "" else "s"}"
    if months < 0 then "before they were born"
    else if y == 0 then s"${plural(m, "month")} old"
    else if m == 0 then s"${plural(y, "year")} old"
    else s"${plural(y, "year")}, ${plural(m, "month")} old"

  private def kidLabel(kids: List[Kid], id: Option[String]) = id.flatMap(i => kids.find(_.id == i)).map(_.name)

  // ---- The page ----

  private def app: HtmlElement =
    div(
      // Not while a saying is half written or saving: the update reloads the page.
      AppBar.guarded("Sayings", canUpdate = draft.signal.combineWith(saving.signal).map((d, s) => d.trim.isEmpty && !s)),
      mainTag(
      child <-- me.signal.combineWith(view.signal).map {
        case (_, View.Invited(token)) => invitePage(token)
        case (None, _)                => p(cls := "muted", "Loading…")
        case (Some(m), _) if m.families.isEmpty => welcome(m)
        case (Some(_), v) =>
          div(
            header,
            errorBanner,
            v match
              case View.All          => allView
              case View.Settings     => settingsView
              case View.Theirs(id)   => theirView(id)
              case _                 => homeView
          )
      },
    ),
    )

  private def errorBanner: Modifier[HtmlElement] =
    child.maybe <-- error.signal.map(_.map(e => p(cls := "error", e, onClick --> (_ => error.set(None)))))

  private def header: HtmlElement =
    div(
      cls := "top",
      h1(router.link(View.Home, child.text <-- family.map(_.fold("Sayings")(titleOf)))),
      div(
        cls := "top-tools",
        child.maybe <-- me.signal.combineWith(family).map { (m, f) =>
          m.filter(_.families.size > 1).map(m =>
            select(
              cls := "switcher", aria.label := "Family",
              m.families.map(x => option(value := x.id, selected := f.exists(_.id == x.id), x.name)),
              onChange.mapToValue --> (id => chooseFamily(id)),
            )
          )
        },
        router.link(View.Settings, cls := "gear", aria.label := "Family settings", title := "Family settings", "⚙︎"),
      ),
    )

  private def homeView: HtmlElement =
    div(
      compose,
      child.maybe <-- justSaved.signal.map(_.map(s => div(h2("Saved"), card(s)))),
      div(
        cls := "section-head",
        h2("From the archive"),
        button(cls := "button small", "Another", onClick --> (_ => loadRandom())),
      ),
      child <-- random.signal.map(_.fold[HtmlElement](p(cls := "muted", "Nothing written down yet."))(card)),
      router.link(View.All,
        cls := "button see-all",
        child.text <-- family.map(_.fold("See all the sayings")(f => if f.count == 0 then "See all the sayings" else s"See all ${f.count} sayings")),
      ),
    )

  private def allView: HtmlElement =
    div(
      router.link(View.Home, cls := "back", "← Write one down"),
      div(
        cls := "toolbar",
        input(
          typ := "search", cls := "search", placeholder := "Search",
          controlled(value <-- search.signal, onInput.mapToValue --> search),
        ),
        span(cls := "count", text <-- filtered.combineWith(sayings.signal).map((f, all) => s"${f.size} of ${all.size}")),
      ),
      child <-- loading.signal.map(l => if l then p(cls := "muted", "Loading…") else emptyNode),
      div(children <-- filtered.map(_.map(card))),
    )

  private def matches(s: Saying, q: String) =
    val needle = q.trim.toLowerCase
    needle.isEmpty || s.text.toLowerCase.contains(needle) || s.authorName.toLowerCase.contains(needle) ||
      s.kidName.exists(_.toLowerCase.contains(needle))

  private val filtered: Signal[List[Saying]] =
    sayings.signal.combineWith(search.signal).map((all, q) => all.filter(matches(_, q)))

  /** Another family's sayings, read-only, while they share with this one. */
  private def theirView(otherId: String): HtmlElement =
    val list  = Var(Option.empty[Either[String, List[Saying]]])
    val query = Var("")
    current.foreach(f =>
      get[List[Saying]](s"/api/families/${f.id}/seeing/$otherId/entries").onComplete(r => list.set(Some(r.toEither.left.map(_.getMessage))))
    )
    div(
      router.link(View.Settings, cls := "back", "← Family settings"),
      // The search box sits outside what re-renders, so typing in it never replaces it.
      child.maybe <-- list.signal.map(_.flatMap(_.toOption).map(all =>
        h2(cls := "their-name", all.headOption.flatMap(_.fromFamily).fold("Their sayings")(n => s"From $n"))
      )),
      div(
        cls := "toolbar",
        input(typ := "search", cls := "search", placeholder := "Search", controlled(value <-- query.signal, onInput.mapToValue --> query)),
        span(cls := "count", child.text <-- list.signal.combineWith(query.signal).map {
          case (Some(Right(all)), q) => s"${all.count(matches(_, q))} of ${all.size}"
          case _                     => ""
        }),
      ),
      child <-- list.signal.combineWith(query.signal).map {
        case (None, _)             => p(cls := "muted", "Loading…")
        case (Some(Left(e)), _)    => p(cls := "error", e)
        case (Some(Right(all)), q) => div(all.filter(matches(_, q)).map(card))
      },
    )

  private def compose: HtmlElement =
    div(
      cls := "compose",
      textArea(
        rows := 4,
        placeholder <-- family.combineWith(kidChoice.signal).map { (f, k) =>
          f.flatMap(f => kidLabel(f.kids, k).orElse(Option.when(f.kids.size == 1)(f.kids.head.name))).fold("What did they say?")(n => s"What did $n say?")
        },
        controlled(value <-- draft.signal, onInput.mapToValue --> draft),
        // Cmd/Ctrl+Enter saves, for typing on a laptop.
        onKeyDown.filter(e => e.key == "Enter" && (e.metaKey || e.ctrlKey)) --> (_ => save()),
      ),
      // With two or more kids: who said it. Remembered for next time.
      child.maybe <-- family.map(_.filter(_.kids.size > 1).map(f =>
        div(
          cls := "kid-chips", role := "radiogroup", aria.label := "Who said it",
          f.kids.map(k =>
            button(
              typ := "button", cls := "chip",
              cls("on") <-- kidChoice.signal.map(_.contains(k.id)),
              aria.checked <-- kidChoice.signal.map(_.contains(k.id).toString),
              role := "radio", k.name,
              onClick --> { _ =>
                kidChoice.set(Some(k.id))
                Storage.set(kidKey(f.id), k.id)
              },
            )
          ),
        )
      )),
      div(
        cls := "row",
        child <-- fileInputKey.signal.map(_ =>
          label(
            cls := "button photo-button",
            "📷 Photos",
            input(typ := "file", accept := "image/*", multiple := true, display := "none",
              onChange.mapToFiles --> (fs => files.set(fs.toList))),
          )
        ),
        child.text <-- files.signal.map(fs => if fs.isEmpty then "" else s"${fs.size} photo${if fs.size == 1 then "" else "s"}"),
        button(
          cls := "button primary save",
          disabled <-- saving.signal.combineWith(draft.signal, files.signal).combineWith(family.combineWith(kidChoice.signal)).map {
            case (s, d, fs, f, k) =>
              s || (d.trim.isEmpty && fs.isEmpty) || f.exists(f => f.kids.size > 1 && !k.exists(id => f.kids.exists(_.id == id)))
          },
          child.text <-- saving.signal.map(if _ then "Saving…" else "Save"),
          onClick --> (_ => save()),
        ),
      ),
      p(
        cls := "muted",
        child.text <-- name.signal.map(n => if n.isEmpty then "Writing under your account's name. " else s"Writing as $n. "),
        a(href := "#", "Change", onClick.preventDefault --> (_ => rename())),
      ),
    )

  private def card(s: Saying): HtmlElement =
    val own = s.fromFamily.isEmpty
    div(
      cls := "card",
      s.fromFamily.fold(emptyNode)(n => div(cls := "from", s"From $n")),
      div(
        cls := "when",
        span(cls := "date", when(s.createdAt)),
        (s.kidName, s.kidBirthDate) match
          case (Some(n), Some(b)) =>
            val many = current.exists(_.kids.size > 1) || !own
            span(cls := "age", if many then s"$n, ${ageOn(s.createdAt, b)}" else ageOn(s.createdAt, b))
          case (Some(n), None) if !own || current.exists(_.kids.size > 1) => span(cls := "age", n)
          case _ => emptyNode,
      ),
      Option.when(s.text.nonEmpty)(p(cls := "text", s.text)),
      Option.when(s.photos.nonEmpty)(
        div(cls := "photos", s.photos.map(id => a(href := s"/photos/$id", target := "_blank", img(src := s"/photos/$id", loadingAttr := "lazy", alt := "photo"))))
      ),
      div(
        cls := "meta",
        span(s"written by ${s.authorName}"),
        Option.when(own)(label(cls := "link", "add photo",
          input(typ := "file", accept := "image/*", multiple := true, display := "none",
            onChange.mapToFiles --> (fs => addPhotos(s, fs.toList))))),
        Option.when(s.mine)(a(href := "#", cls := "link", "delete", onClick.preventDefault --> (_ => delete(s)))),
      ),
    )

  private val loadingAttr = htmlAttr("loading", com.raquo.laminar.codecs.StringAsIsCodec)

  // ---- A link to pass on ----

  /** A link someone else opens: the phone's share sheet where there is one, else copied. */
  private def linkBox(invite: Invite, what: String): HtmlElement =
    val copied = Var(false)
    val nav    = dom.window.navigator.asInstanceOf[js.Dynamic]
    val days   = math.max(1, math.round((new js.Date(invite.expiresAt).getTime() - js.Date.now()) / 86400000.0).toInt)
    div(
      cls := "linkbox",
      p(cls := "muted", s"$what It works once, for the next $days days."),
      input(typ := "text", readOnly := true, value := invite.url, onFocus --> (e => e.target.asInstanceOf[dom.html.Input].select())),
      div(
        cls := "row",
        if !js.isUndefined(nav.share) then
          button(cls := "button primary save", "Share…", onClick --> (_ =>
            nav.share(js.Dynamic.literal(title = "Sayings", text = what, url = invite.url)).asInstanceOf[js.Promise[Unit]].toFuture.failed.foreach(_ => ())
          ))
        else emptyNode,
        button(cls := "button small", child.text <-- copied.signal.map(if _ then "Copied" else "Copy link"), onClick --> (_ =>
          dom.window.navigator.clipboard.writeText(invite.url).toFuture.foreach(_ => copied.set(true))
        )),
      ),
    )

  // ---- Settings ----

  private def settingsView: HtmlElement =
    val f = current.get
    val members = Var(List.empty[Member])
    val invites = Var(List.empty[Invite])
    val shares  = Var(Shares(Nil, Nil))
    val fresh   = Var(Option.empty[(Invite, String)]) // a link just made, and what it's for
    val problem = Var(Option.empty[String])
    def reload(): Unit =
      get[List[Member]](s"/api/families/${f.id}/members").foreach(members.set)
      get[List[Invite]](s"/api/families/${f.id}/invites").foreach(invites.set)
      get[Shares](s"/api/families/${f.id}/shares").foreach(shares.set)
    def act(work: Future[?], after: () => Unit = () => ()): Unit =
      problem.set(None)
      work.onComplete(_.fold(e => problem.set(Some(e.getMessage)), _ => { reload(); after() }))
    def makeLink(kind: String, what: String): Unit =
      problem.set(None)
      request(dom.HttpMethod.POST, s"/api/families/${f.id}/invites", Some(Map("kind" -> kind).toJson)).onComplete(_.fold(
        e => problem.set(Some(e.getMessage)),
        t => t.fromJson[Invite].foreach { i => fresh.set(Some((i, what))); reload() },
      ))
    reload()

    val familyName = Var(f.name)
    div(
      cls := "settings",
      router.link(View.Home, cls := "back", "← Back to the sayings"),
      child.maybe <-- problem.signal.map(_.map(e => p(cls := "error", e))),

      sectionTag(
        h2("Family"),
        div(
          cls := "row",
          input(typ := "text", cls := "field", aria.label := "Family name", maxLength := 60, controlled(value <-- familyName, onInput.mapToValue --> familyName)),
          button(cls := "button small", "Save", disabled <-- familyName.signal.map(n => n.trim.isEmpty || n.trim == f.name), onClick --> (_ =>
            act(request(dom.HttpMethod.PUT, s"/api/families/${f.id}", Some(Map("name" -> familyName.now().trim).toJson)), () => loadMe())
          )),
        ),
        p(cls := "muted", "Shown to families you share with."),
      ),

      sectionTag(
        h2("Kids"),
        f.kids.map(k => kidRow(Some(k), f, (body, method, url) => act(request(method, url, body), () => loadMe()))),
        kidRow(None, f, (body, method, url) => act(request(method, url, body), () => loadMe())),
      ),

      sectionTag(
        h2("People"),
        ul(cls := "plain", children <-- members.signal.map(_.map(m =>
          li(
            cls := "person",
            span(m.email, if m.me then span(cls := "muted", " (you)") else emptyNode),
            button(cls := "text-button", if m.me then "Leave" else "Remove", onClick --> { _ =>
              val ask = if m.me then s"Leave ${f.name}? You'll need a new invite to come back." else s"Remove ${m.email} from ${f.name}?"
              Dialog.confirm(ask, yes = if m.me then "Leave" else "Remove", danger = true):
                act(request(dom.HttpMethod.DELETE, s"/api/families/${f.id}/members/${js.URIUtils.encodeURIComponent(m.email)}"),
                  () => if m.me then { familyId.set(None); Storage.remove(FamilyKey); goHome(); loadMe() })
            }),
          )
        ))),
        button(cls := "button primary save", "Invite someone to the family", onClick --> (_ =>
          makeLink("join", s"Join ${f.name} on Sayings, with whatever account you like.")
        )),
      ),

      child.maybe <-- fresh.signal.map(_.map((i, what) => linkBox(i, what))),

      sectionTag(
        h2("Sharing"),
        child <-- shares.signal.map { s =>
          div(
            if s.seeing.isEmpty then p(cls := "muted", "No other families share with you yet.")
            else
              div(
                p(cls := "muted", "Their sayings come up in your random ones, and you can read their list."),
                ul(cls := "plain", s.seeing.map(o =>
                  li(cls := "person", router.link(View.Theirs(o.id), s"${o.name} (${o.count})"),
                    button(cls := "text-button", "Stop including", onClick --> (_ =>
                      Dialog.confirm(s"Stop seeing ${o.name}'s sayings? They'd need to send a new link to undo this.", yes = "Stop including", danger = true):
                        act(request(dom.HttpMethod.DELETE, s"/api/families/${f.id}/shares/seeing/${o.id}"), () => loadRandom())
                    ))))),
              ),
            if s.sharingWith.isEmpty then emptyNode
            else
              div(
                p(cls := "muted", "You share your sayings with:"),
                ul(cls := "plain", s.sharingWith.map(o =>
                  li(cls := "person", span(o.name),
                    button(cls := "text-button", "Stop sharing", onClick --> (_ =>
                      Dialog.confirm(s"Stop sharing your sayings with ${o.name}?", yes = "Stop sharing", danger = true):
                        act(request(dom.HttpMethod.DELETE, s"/api/families/${f.id}/shares/sharing/${o.id}"))
                    ))))),
              ),
          )
        },
        button(cls := "button small", "Share our sayings with another family", onClick --> (_ =>
          makeLink("share", s"${f.name} would like to share their kids' sayings with your family.")
        )),
        p(cls := "muted", "Their photos and yours stay private either way."),
      ),

      child.maybe <-- invites.signal.map(list => Option.when(list.nonEmpty)(
        sectionTag(
          h2("Unused links"),
          ul(cls := "plain", list.map(i =>
            li(cls := "person",
              span(i.kind match
                case "join"       => "Join the family"
                case "share"      => "See our sayings"
                case _            => "Start a family"
              , span(cls := "muted", s" · until ${new js.Date(i.expiresAt).toLocaleDateString()}")),
              button(cls := "text-button", "Cancel", onClick --> (_ => act(request(dom.HttpMethod.DELETE, s"/api/families/${f.id}/invites/${i.token}")))),
            ))),
        )
      )),

      sectionTag(
        h2("Friends"),
        p(cls := "muted", "Sayings is invite-only. Send a friend a link to start their own family's sayings."),
        button(cls := "button small", "Invite a friend to start their own", onClick --> (_ =>
          makeLink("new_family", "Start your family's own Sayings: a place to write down the funny and sweet things your kids say.")
        )),
      ),

      child.maybe <-- me.signal.map(_.filter(_.canStartFamily).map(_ =>
        sectionTag(h2("Another family"), newFamilyForm(None))
      )),

      p(cls := "muted signed-in", child.text <-- me.signal.map(_.fold("")(m => s"Signed in as ${m.email}. ")), com.billding.platform.client.SignOut.link("Sign out")),
    )

  /** One kid's name and birthday, saved on its own; `None` is the row for adding one. */
  private def kidRow(kid: Option[Kid], f: Family, send: (Option[String], dom.HttpMethod, String) => Unit): HtmlElement =
    val kidName = Var(kid.fold("")(_.name))
    val born    = Var(kid.flatMap(_.birthDate).getOrElse(""))
    val changed = kidName.signal.combineWith(born.signal).map((n, b) => n.trim.nonEmpty && kid.forall(k => n.trim != k.name || b != k.birthDate.getOrElse("")))
    def body = Some(NewKid(kidName.now().trim, Option(born.now()).filter(_.nonEmpty)).toJson)
    div(
      cls := "kid-row",
      input(typ := "text", cls := "field", placeholder := (if kid.isEmpty then "Add a kid: name" else "Name"), maxLength := 40, aria.label := "Kid's name",
        controlled(value <-- kidName, onInput.mapToValue --> kidName)),
      input(typ := "date", cls := "field date", aria.label := "Birthday", controlled(value <-- born, onInput.mapToValue --> born)),
      button(cls := "button small", if kid.isEmpty then "Add" else "Save", disabled <-- changed.map(!_), onClick --> { _ =>
        kid match
          case Some(k) => send(body, dom.HttpMethod.PUT, s"/api/families/${f.id}/kids/${k.id}")
          case None    => send(body, dom.HttpMethod.POST, s"/api/families/${f.id}/kids"); kidName.set(""); born.set("")
      }),
      kid.fold(emptyNode)(k =>
        button(cls := "text-button", "Remove", onClick --> (_ =>
          Dialog.confirm(s"Remove ${k.name}? Their sayings stay, without a name or age.", yes = "Remove", danger = true):
            send(None, dom.HttpMethod.DELETE, s"/api/families/${f.id}/kids/${k.id}")
        ))
      ),
    )

  // ---- Starting a family ----

  /** A family's name and its kids. With an invite token, the new family comes from that link. */
  private def newFamilyForm(token: Option[String]): HtmlElement =
    val familyName = Var("")
    // Each row keeps its own name and birthday, so typing changes only that row's values and never
    // rebuilds the rows (which would replace the box being typed in and close a phone's keyboard).
    final case class KidDraft(name: Var[String], born: Var[String])
    val kids       = Var(List(KidDraft(Var(""), Var(""))))
    val busy       = Var(false)
    val problem    = Var(Option.empty[String])
    def submit(): Unit =
      val body = s"""{"name":${familyName.now().trim.toJson},"kids":${kids.now().map(k => (k.name.now().trim, k.born.now())).filter(_._1.nonEmpty).map((n, b) => NewKid(n, Option(b).filter(_.nonEmpty))).toJson}}"""
      busy.set(true)
      problem.set(None)
      val url = token.fold("/api/families")(t => s"/api/invites/$t/accept")
      request(dom.HttpMethod.POST, url, Some(body)).onComplete { r =>
        busy.set(false)
        r.fold(
          e => problem.set(Some(e.getMessage)),
          t => {
            val id = t.fromJson[Map[String, String]].toOption.flatMap(_.get("familyId"))
              .orElse(t.fromJson[Family].toOption.map(_.id))
            loadMe(() => { id.foreach(chooseFamily); goHome() })
          },
        )
      }
    div(
      cls := "new-family",
      label("Your family's name", input(typ := "text", cls := "field", placeholder := "The Smiths", maxLength := 60,
        controlled(value <-- familyName, onInput.mapToValue --> familyName))),
      p(cls := "muted", "Kids (you can add more later):"),
      // Rows are only ever added, so the list re-renders on "+ Another kid" alone.
      children <-- kids.signal.map(_.map(k =>
        div(
          cls := "kid-row",
          input(typ := "text", cls := "field", placeholder := "Name", maxLength := 40, aria.label := "Kid's name",
            controlled(value <-- k.name, onInput.mapToValue --> k.name)),
          input(typ := "date", cls := "field date", aria.label := "Birthday", controlled(value <-- k.born, onInput.mapToValue --> k.born)),
        )
      )),
      button(cls := "text-button", "+ Another kid", onClick --> (_ => kids.update(_ :+ KidDraft(Var(""), Var(""))))),
      child.maybe <-- problem.signal.map(_.map(e => p(cls := "error", e))),
      button(cls := "button primary save", disabled <-- busy.signal.combineWith(familyName.signal).map((b, n) => b || n.trim.isEmpty),
        child.text <-- busy.signal.map(if _ then "Starting…" else "Start our family's sayings"), onClick --> (_ => submit())),
    )

  /** Signed in, but in no family yet. */
  private def welcome(m: Me): HtmlElement =
    div(
      h1("Sayings"),
      p("A place to write down the funny and sweet things your kids say, and read them back years later."),
      if m.canStartFamily then div(h2("Start your family"), newFamilyForm(None))
      else
        div(
          p(cls := "muted", "Sayings is invite-only. Ask someone in your family for a link to join, or a friend for a link to start your own."),
          p(cls := "muted signed-in", s"Signed in as ${m.email}. ", com.billding.platform.client.SignOut.link("Use a different account")),
        ),
    )

  // ---- Opening an invite link ----

  private def invitePage(token: String): HtmlElement =
    val info    = Var(Option.empty[Either[String, InviteInfo]])
    val busy    = Var(false)
    val problem = Var(Option.empty[String])
    val into    = Var(Option.empty[String])
    get[InviteInfo](s"/api/invites/$token").onComplete(r => info.set(Some(r.toEither.left.map(_.getMessage))))
    def accept(body: String): Unit =
      busy.set(true)
      problem.set(None)
      request(dom.HttpMethod.POST, s"/api/invites/$token/accept", Some(body)).onComplete { r =>
        busy.set(false)
        r.fold(
          e => problem.set(Some(e.getMessage)),
          t => {
            val id = t.fromJson[Map[String, String]].toOption.flatMap(_.get("familyId"))
            loadMe(() => { id.foreach(chooseFamily); goHome() })
          },
        )
      }
    val home = a(href := "/", "Go to Sayings", onClick.preventDefault --> (_ => goHome()))
    div(
      h1("Sayings"),
      child <-- info.signal.combineWith(me.signal).map {
        case (None, _) => p(cls := "muted", "Loading…")
        case (Some(Left(e)), _) => p(cls := "error", e)
        case (Some(Right(i)), _) if i.status != "ok" =>
          div(p(i.status match
            case "used"    => "That invite link has already been used. Ask for a new one."
            case "expired" => "That invite link has expired. Ask for a new one."
            case _         => "That invite link isn't valid. Check you have the whole link."
          ), home)
        case (Some(Right(i)), m) =>
          i.kind match
            case "join" if i.alreadyMember => div(p(s"You're already in ${i.familyName}."), home)
            case "join" =>
              div(
                p(s"You've been invited to join ", strong(i.familyName), " on Sayings: a place to write down the funny and sweet things the kids say."),
                button(cls := "button primary save", disabled <-- busy, child.text <-- busy.signal.map(if _ then "Joining…" else s"Join ${i.familyName}"),
                  onClick --> (_ => accept("{}"))),
              )
            case "share" =>
              val mine = m.fold(List.empty[Family])(_.families)
              if mine.isEmpty then
                div(p(strong(i.familyName), " would like to share their kids' sayings with your family, but you don't have a family on Sayings yet. Ask whoever sent this for a link to start one."))
              else
                if into.now().isEmpty then into.set(Some(mine.head.id))
                div(
                  p(strong(i.familyName), " would like to share their kids' sayings with your family. If you include them, their sayings come up in your random ones, and you can read their list. Your sayings stay private unless you share them too."),
                  if mine.size > 1 then
                    label("Include them in", select(cls := "switcher", mine.map(f => option(value := f.id, f.name)), onChange.mapToValue --> (v => into.set(Some(v)))))
                  else emptyNode,
                  button(cls := "button primary save", disabled <-- busy, child.text <-- busy.signal.map(if _ then "Including…" else s"Include ${i.familyName}'s sayings"),
                    onClick --> (_ => accept(Map("familyId" -> into.now().getOrElse("")).toJson))),
                  p(home),
                )
            case _ =>
              div(
                p(strong(i.familyName), " invited you to start your own family's Sayings: a place to write down the funny and sweet things your kids say."),
                newFamilyForm(Some(token)),
              )
      },
      child.maybe <-- problem.signal.map(_.map(e => p(cls := "error", e))),
    )
