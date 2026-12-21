package com.billding.list

import com.billding.list.Api.*
import com.billding.platform.testkit.TestDatabase
import com.billding.platform.testkit.Calls.call
import zio.*
import zio.http.*
import zio.json.*
import zio.test.*

/** Siri & Shortcuts: the Shortcut key and POST /shortcut/add. */
object ShortcutSpec extends ZIOSpecDefault:
  private val withDb = if TestDatabase.available then TestAspect.identity else TestAspect.ignore

  private val ana = Some("ana@example.com")
  private val G   = GroceriesId

  /** A request as a Shortcut sends it: no signed-in identity, a bearer key, some body. */
  private def shortcut(
    r: Routes[Any, Response], key: Option[String], body: String, contentType: Option[MediaType] = Some(MediaType.application.json),
    path: String = ShortcutPath, method: Method = Method.POST,
  ): Task[(Status, String)] =
    val base = Request(method = method, url = URL.decode(path).toOption.get, body = Body.fromString(body))
    val withKey  = key.fold(base)(k => base.addHeader(Header.Authorization.Bearer(k)))
    val withType = contentType.fold(withKey)(t => withKey.addHeader(Header.ContentType(t)))
    ZIO.scoped(r.runZIO(withType).flatMap(res => res.body.asString.map(res.status -> _)))

  private def json(text: String, list: Option[String] = None) =
    zio.json.ast.Json.Obj(("text" -> zio.json.ast.Json.Str(text)) :: list.map(l => "list" -> zio.json.ast.Json.Str(l)).toList*).toJson

  private def names(r: Routes[Any, Response], listId: String = G): Task[List[String]] =
    call(r, Method.GET, s"/api/lists/$listId", ana).map((_, b) =>
      b.fromJson[ListView].toOption.get.sections.flatMap(_.rows).map(_.name)
    )

  private def makeKey(r: Routes[Any, Response], who: Option[String] = ana): Task[String] =
    call(r, Method.POST, "/api/shortcut-key", who).map((_, b) => b.fromJson[NewShortcutKey].toOption.get.key)

  def spec = suite("Siri & Shortcuts")(
    suite("reading what was said")(
      test("spoken text parts on commas and \"and\"; a few foods with \"and\" stay whole") {
        assertTrue(
          Spoken.split("milk and eggs") == List("milk", "eggs"),
          Spoken.split("Milk and eggs.") == List("Milk", "eggs"),
          Spoken.split("milk, eggs and bread") == List("milk", "eggs", "bread"),
          Spoken.split("milk, eggs, and bread") == List("milk", "eggs", "bread"),
          Spoken.split("mac and cheese and milk") == List("mac and cheese", "milk"),
          Spoken.split("2 boxes of Mac and Cheese") == List("2 boxes of Mac and Cheese"),
          Spoken.split("half and half, peanut butter and jelly") == List("half and half", "peanut butter and jelly"),
          Spoken.split("candy and sandwiches") == List("candy", "sandwiches"), // "and" inside a word isn't one
          Spoken.split("bread & butter") == List("bread", "butter"),
          Spoken.split("  ") == Nil,
        )
      },
      test("text with new lines (shared from another app) parts on lines and commas only") {
        assertTrue(Spoken.split("salt and pepper to taste\n2 cups flour") == List("salt and pepper to taste", "2 cups flour"))
      },
      test("what Siri says back lists them plainly") {
        assertTrue(
          Spoken.join(List("milk")) == "milk",
          Spoken.join(List("milk", "eggs")) == "milk and eggs",
          Spoken.join(List("milk", "eggs", "bread")) == "milk, eggs and bread",
        )
      },
      test("a body is JSON, a form, or plain text") {
        assertTrue(
          ListApi.readShortcut("application/json", """{"text":"milk","list":"Costco"}""") == Right(ListApi.ShortcutBody(Some("milk"), Some("Costco"))),
          ListApi.readShortcut("application/x-www-form-urlencoded", "text=milk+and+eggs") == Right(ListApi.ShortcutBody(Some("milk and eggs"), None)),
          ListApi.readShortcut("text/plain", "milk and eggs") == Right(ListApi.ShortcutBody(Some("milk and eggs"), None)),
          ListApi.readShortcut("", """{"text":"milk"}""") == Right(ListApi.ShortcutBody(Some("milk"), None)),
          ListApi.readShortcut("application/json", "milk").isLeft,
        )
      },
      test("keys are 32 random bytes, and only their SHA-256 is what's compared") {
        val a = ShortcutKeys.newKey()
        val b = ShortcutKeys.newKey()
        assertTrue(
          a != b, ShortcutKeys.wellFormed(a), a.startsWith("list_"), a.length == 48,
          ShortcutKeys.hash(a) != a, ShortcutKeys.hash(a).length == 43,
          !ShortcutKeys.wellFormed("list_short"), !ShortcutKeys.wellFormed(a.drop(5)),
        )
      },
    ),
    suite("the key")(
      test("made in Settings, shown once, only its hash stored; a new one replaces it; turned off it's gone") {
        ZIO.scoped(TestDatabase.pool(ListApp.Schema).flatMap { ds =>
          for
            r      <- ListApp.build(ds)
            none   <- call(r, Method.GET, "/api/shortcut-key", ana)
            first  <- makeKey(r)
            status <- call(r, Method.GET, "/api/shortcut-key", ana)
            stored <- ZIO.attemptBlocking {
                        val c = ds.getConnection
                        try
                          val rs = c.createStatement().executeQuery("SELECT email, key_hash FROM shortcut_keys")
                          Iterator.continually(rs).takeWhile(_.next()).map(x => (x.getString(1), x.getString(2))).toList
                        finally c.close()
                      }
            ok1    <- shortcut(r, Some(first), json("milk"))
            second <- makeKey(r)
            old    <- shortcut(r, Some(first), json("eggs"))
            ok2    <- shortcut(r, Some(second), json("eggs"))
            off    <- call(r, Method.DELETE, "/api/shortcut-key", ana)
            gone   <- shortcut(r, Some(second), json("bread"))
            after  <- call(r, Method.GET, "/api/shortcut-key", ana)
            anon   <- call(r, Method.POST, "/api/shortcut-key", None)
            items  <- names(r)
          yield assertTrue(
            none._2.fromJson[ShortcutKeyStatus] == Right(ShortcutKeyStatus(on = false)),
            status._2.fromJson[ShortcutKeyStatus].toOption.exists(s => s.on && s.made.isDefined),
            !status._2.contains(first),
            stored == List(("ana@example.com", ShortcutKeys.hash(first))),
            !stored.exists(_._2.contains(first.drop(5))),
            ok1 == (Status.Ok, "Added milk to Groceries."),
            first != second,
            old == (Status.Unauthorized, "Unauthorized"),
            ok2._1 == Status.Ok,
            off._2.fromJson[ShortcutKeyStatus] == Right(ShortcutKeyStatus(on = false)),
            gone == (Status.Unauthorized, "Unauthorized"),
            after._2.fromJson[ShortcutKeyStatus] == Right(ShortcutKeyStatus(on = false)),
            anon._1 == Status.Unauthorized,
            items.sorted == List("eggs", "milk"),
          )
        })
      } @@ withDb,
    ),
    suite("POST /shortcut/add")(
      test("a good key adds to Groceries from JSON or plain text, as its owner, and says what it did") {
        ZIO.scoped(TestDatabase.pool(ListApp.Schema).flatMap { ds =>
          for
            r     <- ListApp.build(ds)
            key   <- makeKey(r)
            a     <- shortcut(r, Some(key), json("Milk and eggs."))
            b     <- shortcut(r, Some(key), "bread, mac and cheese", Some(MediaType.text.plain))
            c     <- shortcut(r, Some(key), "bananas", None)
            d     <- shortcut(r, Some(key), "text=2+cups+flour", Some(MediaType.application.`x-www-form-urlencoded`))
            empty <- shortcut(r, Some(key), json("  "))
            view  <- call(r, Method.GET, s"/api/lists/$G", ana).map(_._2.fromJson[ListView].toOption.get)
          yield assertTrue(
            a == (Status.Ok, "Added Milk and eggs to Groceries."),
            b == (Status.Ok, "Added bread and mac and cheese to Groceries."),
            c == (Status.Ok, "Added bananas to Groceries."),
            d == (Status.Ok, "Added 2 cups flour to Groceries."),
            empty == (Status.BadRequest, "I didn't catch anything to add."),
            view.sections.flatMap(_.rows).map(_.name).sorted == List("Milk", "bananas", "bread", "eggs", "flour", "mac and cheese"),
            view.sections.flatMap(_.rows).forall(_.addedBy == "Ana"),
          )
        })
      } @@ withDb,
      test("a named list, by name in the body or ?list=; an unknown one is said") {
        ZIO.scoped(TestDatabase.pool(ListApp.Schema).flatMap { ds =>
          for
            r       <- ListApp.build(ds)
            _       <- call(r, Method.POST, "/api/lists", ana, NewList("costco", "Costco", Kind.Shopping).toJson)
            key     <- makeKey(r)
            a       <- shortcut(r, Some(key), json("paper towels", Some("costco")))
            b       <- shortcut(r, Some(key), "batteries", Some(MediaType.text.plain), path = s"$ShortcutPath?list=Costco")
            unknown <- shortcut(r, Some(key), json("milk", Some("Target")))
            costco  <- names(r, "costco")
            groc    <- names(r)
          yield assertTrue(
            a == (Status.Ok, "Added paper towels to Costco."),
            b == (Status.Ok, "Added batteries to Costco."),
            unknown == (Status.NotFound, "There's no list called Target."),
            costco.sorted == List("batteries", "paper towels"),
            groc.isEmpty,
          )
        })
      } @@ withDb,
      test("no key, a bad key, or a key whose owner lost the grant: a bare 401 and nothing added") {
        ZIO.scoped(TestDatabase.pool(ListApp.Schema).flatMap { ds =>
          for
            granted <- Ref.make(true)
            r       <- ListApp.build(ds, _ => granted.get)
            key     <- makeKey(r)
            none    <- shortcut(r, None, json("milk"))
            junk    <- shortcut(r, Some("nonsense"), json("milk"))
            guess   <- shortcut(r, Some(ShortcutKeys.newKey()), json("milk"))
            basic   <- ZIO.scoped(r.runZIO(Request.post(ShortcutPath, Body.fromString("milk")).addHeader(Header.Authorization.Basic("ana", key)))
                         .flatMap(res => res.body.asString.map(res.status -> _)))
            _       <- granted.set(false)
            lost    <- shortcut(r, Some(key), json("milk"))
            items   <- names(r)
          yield assertTrue(
            List(none, junk, guess, basic, lost).forall(_ == (Status.Unauthorized, "Unauthorized")),
            items.isEmpty,
          )
        })
      } @@ withDb,
      test("the key opens nothing else: every other route still wants a signed-in person") {
        ZIO.scoped(TestDatabase.pool(ListApp.Schema).flatMap { ds =>
          for
            r     <- ListApp.build(ds)
            key   <- makeKey(r)
            tries <- ZIO.foreach(List(
                       Method.GET    -> s"/api/lists/$G",
                       Method.GET    -> "/api/lists",
                       Method.POST   -> s"/api/lists/$G/items",
                       Method.GET    -> "/api/shortcut-key",
                       Method.POST   -> "/api/shortcut-key",
                       Method.DELETE -> "/api/shortcut-key",
                       Method.GET    -> "/api/me",
                       Method.POST   -> "/api/parse",
                     ))((m, p) => shortcut(r, Some(key), AddItems(List(Piece("x1", "milk"))).toJson, path = p, method = m))
            still <- shortcut(r, Some(key), json("milk"))
          yield assertTrue(
            tries.forall(_._1 == Status.Unauthorized),
            still._1 == Status.Ok,
            ListApp.publicPaths == Set(ShortcutPath),
          )
        })
      } @@ withDb,
      test("at most 30 adds a minute per key") {
        ZIO.scoped(TestDatabase.pool(ListApp.Schema).flatMap { ds =>
          for
            r     <- ListApp.build(ds)
            key   <- makeKey(r)
            other <- makeKey(r, Some("bill@example.com"))
            many  <- ZIO.foreach(1 to 30)(i => shortcut(r, Some(key), json(s"thing $i")))
            over  <- shortcut(r, Some(key), json("one more"))
            his   <- shortcut(r, Some(other), json("his"))
          yield assertTrue(
            many.forall(_._1 == Status.Ok),
            over._1 == Status.TooManyRequests,
            his._1 == Status.Ok,
          )
        })
      } @@ withDb,
      test("the limiter forgets a minute later") {
        for
          limit <- ShortcutLimit.make(max = 2, window = 1.minute)
          a     <- limit.allow("k")
          b     <- limit.allow("k")
          c     <- limit.allow("k")
          _     <- TestClock.adjust(61.seconds)
          d     <- limit.allow("k")
        yield assertTrue(a, b, !c, d)
      },
    ),
  ) @@ TestAspect.withLiveRandom
