package com.billding.platform.client

import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom
import zio.json.*

import scala.collection.mutable
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future
import scala.scalajs.js
import scala.scalajs.js.Thenable.Implicits.*

/** Writes that wait on the device for a signal, the other half of [[Cached]]: each is kept in
  * device storage, sent at once when it can be, and otherwise sent again, in order, when the
  * connection comes back (on opening the page, on `online`, and on the page being shown again:
  * Safari has no Background Sync). The page changes what it shows straight away (`optimistic`), so
  * a tap works the same with no signal. Ids for new things must be made on the phone, so a write
  * sent twice does nothing extra.
  *
  * What the server says decides what happens to a write: an answer takes it off the queue; no
  * answer, a 5xx, 401, 408 or 429 keeps it and tries again later (1, 2, 4… up to 30 seconds, see
  * [[Reconnect]]); any other 4xx drops it, logs it and tells `rejected`, since sending it again
  * would only be refused again.
  *
  * {{{
  * val outbox = Outbox("myapp", rejected = r => failed.set(Some(r.error)))
  * val notes  = Cached[List[Note]]("myapp.notes", "/api/notes")
  * outbox.keep(notes)   // its refreshes wait for queued writes, and it refreshes after a replay
  * notes.start(); outbox.start()
  * outbox.post("/api/notes", Note(newId, "milk").toJson, optimistic = notes.update(_ :+ note),
  *   reply = text => Http.read[List[Note]](text).foreach(notes.set))
  * div(outbox.chip(), ...)   // "Offline · 2 waiting" while anything waits
  * }}}
  */
final class Outbox(name: String, rejected: Outbox.Rejected => Unit = _ => ()):
  import Outbox.*

  private val key       = s"$name.outbox"
  private val count     = Var(queue.writes.size)
  private val online    = Var(dom.window.navigator.onLine)
  private val replies   = mutable.Map.empty[String, String => Unit]
  private val kept      = mutable.ListBuffer.empty[Cached[?]]
  private var busy      = false
  private var refreshAfter = false
  private val reconnect = Reconnect(() => flush())

  /** How many writes are waiting to reach the server (the one being sent included). */
  val pending: Signal[Int] = count.signal

  /** Whether the last try didn't get through (no signal, or the server is down): writes wait. */
  val stuck: Signal[Boolean] = reconnect.waiting

  dom.window.addEventListener("online", (_: dom.Event) => { online.set(true); flush() })
  dom.window.addEventListener("offline", (_: dom.Event) => online.set(false))
  BackOnScreen(flush())
  // Another tab of the same app queued or sent something.
  dom.window.addEventListener("storage", (e: dom.StorageEvent) => if e.key == key then count.set(queue.writes.size))

  /** `caches` show what these writes change: a refresh waits while anything is queued (so the
    * server's older copy doesn't hide what was just done here), and they're fetched again once a
    * replay empties the queue.
    */
  def keep(caches: Cached[?]*): Unit =
    caches.foreach { c =>
      kept += c
      c.holdWhile(() => queue.writes.nonEmpty)
    }

  /** Sends whatever waited from before (a write made offline, then the page closed). */
  def start(): Unit =
    if queue.writes.nonEmpty then refreshAfter = true
    flush()

  def post(path: String, body: String = "", optimistic: => Unit = (), reply: String => Unit = ignore): Unit =
    send("POST", path, body, optimistic, reply)

  def put(path: String, body: String, optimistic: => Unit = (), reply: String => Unit = ignore): Unit =
    send("PUT", path, body, optimistic, reply)

  def delete(path: String, body: String = "", optimistic: => Unit = (), reply: String => Unit = ignore): Unit =
    send("DELETE", path, body, optimistic, reply)

  /** Queues the write, runs `optimistic` (change a [[Cached]] with `update`), and sends it. `reply`
    * gets the server's answer when it comes while this page is open and nothing else is queued
    * behind it; otherwise the kept caches are refreshed once the queue empties instead.
    */
  def send(method: String, path: String, body: String, optimistic: => Unit, reply: String => Unit): Unit =
    val write = Write(newId(), method, path, Option(body).filter(_.nonEmpty))
    save(queue.add(write))
    if reply ne ignore then replies(write.id) = reply
    optimistic
    flush()

  /** A [[Pill]] (with `mods`) while anything waits: "Offline · N waiting" with no signal, "N
    * waiting to save" while the server isn't answering; nothing otherwise.
    */
  def chip(mods: Modifier[HtmlElement]*): HtmlElement =
    div(
      cls := "outbox-chip",
      child.maybe <-- pending.combineWith(stuck, online.signal).map { (n, isStuck, isOnline) =>
        Option.when(n > 0 && (isStuck || !isOnline))(
          Pill.waiting(role := "status", mods, if isOnline then s"$n waiting to save" else s"Offline · $n waiting")
        )
      },
    )

  private def flush(): Unit =
    if !busy then
      queue.next match
        case None =>
          if refreshAfter then
            refreshAfter = false
            kept.foreach(_.refresh())
          kept.foreach(_.released())
        case Some(write) =>
          busy = true
          attempt(write).foreach { result =>
            busy = false
            fate(result) match
              case Fate.Sent(text) =>
                reconnect.connected()
                val rest = save(queue.settle(write.id))
                replies.remove(write.id) match
                  case Some(f) if rest.writes.isEmpty => f(text)
                  case _                              => refreshAfter = true
                flush()
              case Fate.Rejected(status, error) =>
                save(queue.settle(write.id))
                replies.remove(write.id)
                refreshAfter = true
                dom.console.error(js.JSON.stringify(js.Dynamic.literal(
                  stage = s"$name-outbox-rejected", method = write.method, path = write.path, status = status, error = error,
                )))
                rejected(Rejected(write.method, write.path, status, error))
                flush()
              case Fate.Retry(why) =>
                dom.console.info(js.JSON.stringify(js.Dynamic.literal(
                  stage = s"$name-outbox-waiting", method = write.method, path = write.path, waiting = queue.writes.size, why = why,
                )))
                reconnect.dropped()
          }

  private def queue: Queue = Queue.decode(Storage.get(key))

  private def save(q: Queue): Queue =
    if q.writes.isEmpty then Storage.remove(key) else Storage.set(key, q.encode)
    count.set(q.writes.size)
    q

  private def attempt(write: Write): Future[Result] =
    val init = new dom.RequestInit {}
    init.method = write.method.asInstanceOf[dom.HttpMethod]
    write.body.foreach { b =>
      init.headers = js.Dictionary("Content-Type" -> "application/json")
      init.body = b
    }
    // On a dying signal a request can hang for minutes, holding up everything behind it.
    val giveUp = new dom.AbortController()
    init.signal = giveUp.signal
    val timer = dom.window.setTimeout(() => giveUp.abort(), GiveUpMs)
    val answer = dom.fetch(write.path, init).toFuture
      .flatMap(r => r.text().toFuture.map(text => Result.Answered(r.status, text)))
      .recover(e => Result.Unreachable(Option(e.getMessage).getOrElse("no answer")))
    answer.foreach(_ => dom.window.clearTimeout(timer))
    answer

object Outbox:
  /** How long one try may take before it counts as no answer. */
  private val GiveUpMs = 15000

  /** One write as it waits on the device. */
  final case class Write(id: String, method: String, path: String, body: Option[String] = None) derives JsonCodec

  /** A write the server refused, with its words for why. */
  final case class Rejected(method: String, path: String, status: Int, error: String)

  /** What came back from one try. */
  enum Result:
    case Answered(status: Int, text: String)
    case Unreachable(why: String)

  /** What to do with the write after a try. */
  enum Fate:
    case Sent(reply: String)
    case Rejected(status: Int, error: String)
    case Retry(why: String)

  /** Kept: 2xx. Tried again: no answer, 5xx, 401 (signing in again), 408, 429. Dropped: other 4xx. */
  def fate(result: Result): Fate = result match
    case Result.Unreachable(why)                                       => Fate.Retry(why)
    case Result.Answered(s, text) if s >= 200 && s < 300               => Fate.Sent(text)
    case Result.Answered(s, _) if s == 401 || s == 408 || s == 429     => Fate.Retry(s"status $s")
    case Result.Answered(s, text) if s >= 400 && s < 500               => Fate.Rejected(s, errorOf(text, s))
    case Result.Answered(s, _)                                         => Fate.Retry(s"status $s")

  /** The server's `{"error": "..."}`, or a plain description. */
  def errorOf(text: String, status: Int): String =
    text.fromJson[Map[String, String]].toOption.flatMap(_.get("error")).getOrElse(s"Something went wrong ($status).")

  /** The writes in the order they were made. */
  final case class Queue(writes: Vector[Write]):
    def add(w: Write): Queue          = Queue(writes :+ w)
    def next: Option[Write]           = writes.headOption
    def settle(id: String): Queue     = Queue(writes.filterNot(_.id == id))
    def encode: String                = writes.toList.toJson

  object Queue:
    val empty: Queue = Queue(Vector.empty)

    /** What storage held; nothing if it's missing or no longer reads. */
    def decode(text: Option[String]): Queue =
      text.flatMap(_.fromJson[List[Write]].toOption).fold(empty)(ws => Queue(ws.toVector))

  private[client] val ignore: String => Unit = _ => ()

  private def newId(): String =
    js.Dynamic.global.crypto.randomUUID().asInstanceOf[String]
