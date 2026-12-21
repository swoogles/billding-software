package com.billding.platform.client

import zio.test.*

object OutboxSpec extends ZIOSpecDefault:
  import Outbox.*

  private val a = Write("a", "POST", "/api/items", Some("""{"text":"milk"}"""))
  private val b = Write("b", "DELETE", "/api/items/1")
  private val c = Write("c", "PUT", "/api/items/2", Some("{}"))

  def spec = suite("Outbox")(
    test("writes wait in the order they were made, and settling one takes only it off") {
      val q = Queue.empty.add(a).add(b).add(c)
      assertTrue(
        q.next.contains(a),
        q.settle("a").next.contains(b),
        q.settle("b").writes.map(_.id) == Vector("a", "c"),
        q.settle("zzz") == q,
      )
    },
    test("the queue survives a trip through storage, and anything unreadable there is nothing") {
      val q = Queue.empty.add(a).add(b)
      assertTrue(
        Queue.decode(Some(q.encode)) == q,
        Queue.decode(None) == Queue.empty,
        Queue.decode(Some("not json")) == Queue.empty,
      )
    },
    test("an answer sends it; no answer, 5xx, 401, 408 and 429 try again; other 4xx drop it with the server's words") {
      assertTrue(
        fate(Result.Answered(200, "{}")) == Fate.Sent("{}"),
        fate(Result.Answered(204, "")) == Fate.Sent(""),
        fate(Result.Unreachable("offline")) == Fate.Retry("offline"),
        fate(Result.Answered(503, "")).isInstanceOf[Fate.Retry],
        fate(Result.Answered(401, "")).isInstanceOf[Fate.Retry],
        fate(Result.Answered(429, "")).isInstanceOf[Fate.Retry],
        fate(Result.Answered(400, """{"error":"Give it a name."}""")) == Fate.Rejected(400, "Give it a name."),
        fate(Result.Answered(404, "nope")) == Fate.Rejected(404, "Something went wrong (404)."),
      )
    },
  )
