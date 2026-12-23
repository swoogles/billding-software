package com.billding.platform.hosting

import zio.*
import zio.http.*
import zio.http.ChannelEvent.Read
import zio.json.*

/** Changes pushed to open pages over a WebSocket, so a page shows what others did at once instead
  * of asking every few seconds. Pages watch a key (a discussion, a board); the app publishes to
  * that key when it changes. Its browser half is platform/client's `LiveUpdates`.
  *
  * {{{
  * live <- LiveUpdates.make[UUID, Changed]
  * // a route, behind the app's own access check:
  * Method.GET / "api" / "boards" / string("id") / "live" -> handler(... live.watch(id, Changed.everything))
  * // wherever the board changes:
  * live.publish(id, Changed(cards = true))
  * }}}
  *
  * A message says what changed, and the page fetches it through the API as usual. That keeps
  * per-person answers (what only you may see) in the API, and a page that missed messages while
  * offline catches up from the `hello` it gets on reconnecting.
  *
  * Kept in memory: the host is one JVM. Fine for a page that also loads on its own; not a queue.
  */
final class LiveUpdates[K, M: JsonEncoder] private (hub: Hub[(K, M)]):
  /** Tells every page watching `key`. */
  def publish(key: K, message: M): UIO[Unit] = hub.publish(key -> message).unit

  /** Tells them after `delay`: for something that runs out on its own, such as a hold that expires. */
  def publishAfter(key: K, delay: Duration, message: M): UIO[Unit] =
    publish(key, message).delay(delay).forkDaemon.unit

  /** The WebSocket for a page watching `key`. It gets `hello` once it is subscribed (so it can load
    * what it shows, knowing nothing published after that is missed), then every message for `key`.
    * In between, a beat (the text `ping`, which isn't JSON) goes out at once and every 10 seconds:
    * the browser never shows a page WebSocket's own pings, and a page that stops hearing beats
    * knows its connection has died without saying so. It also keeps proxies from closing a quiet
    * one. What the page sends is ignored.
    *
    * `look` is for data something else writes too, straight to the database, so nobody publishes: a
    * short text that differs after any change to what's shown (hash the rows' `xmin`). It's asked
    * every [[LiveUpdates.LookEvery]], and `hello` goes out again when it differs. A page that hasn't
    * heard of a change for [[LiveUpdates.LookFor]] stops asking until it does, so one left open
    * doesn't keep the database awake. A change published here is found by `look` as well, so the
    * page may load it twice.
    */
  def watch(key: K, hello: M, look: Option[Task[String]] = None): UIO[Response] =
    Handler.webSocket { channel =>
      ZIO.scoped {
        hub.subscribe.flatMap { messages =>
          def send(m: M) = channel.send(Read(WebSocketFrame.text(m.toJson)))
          val out   =
            for
              // Looked at before the page loads, so a change made while it loads isn't missed.
              seen   <- ZIO.foreach(look)(_.timeout(5.seconds).map(_.getOrElse("")).orElseSucceed(""))
              active <- Clock.nanoTime.flatMap(Ref.make(_))
              used    = Clock.nanoTime.flatMap(active.set)
              _      <- send(hello)
              told    = messages.take.flatMap((k, m) => (used *> send(m)).when(k == key)).forever
              _      <- (look, seen) match
                          case (Some(l), Some(first)) => told.race(elsewhere(l, first, active, used *> send(hello)))
                          case _                      => told
            yield ()
          val beats = (channel.send(Read(WebSocketFrame.text(LiveUpdates.Beat))) *> ZIO.sleep(LiveUpdates.BeatEvery)).forever
          val in    = channel.receiveAll(_ => ZIO.unit)
          out.race(beats).race(in)
        }
      }
    }.toResponse

  /** Runs `changed` whenever `look` answers differently, as long as the page is in use. */
  private def elsewhere(look: Task[String], first: String, active: Ref[Long], changed: Task[Unit]): Task[Nothing] =
    Ref.make(first).flatMap { seen =>
      val check =
        look.foldZIO(
          _ => ZIO.sleep(LiveUpdates.RestAfterFailure), // whoever wrote `look` logs why
          now => seen.getAndSet(now).flatMap(was => changed.when(was != now)).unit,
        )
      val inUse = active.get.zipWith(Clock.nanoTime)((last, now) => now - last < LiveUpdates.LookFor.toNanos)
      (ZIO.sleep(LiveUpdates.LookEvery) *> check.whenZIO(inUse)).forever
    }

object LiveUpdates:
  /** Known to platform/client's `LiveUpdates` too. */
  val Beat                = "ping"
  val BeatEvery: Duration = 10.seconds

  /** How often a `look` is asked, and for how long after the last change. */
  val LookEvery: Duration                = 3.seconds
  val LookFor: Duration                  = 30.minutes
  private val RestAfterFailure: Duration = 15.seconds

  /** A sliding hub: a page that can't keep up loses the oldest messages, never the server. Messages
    * say "this changed", so a newer one covers an older one.
    */
  def make[K, M: JsonEncoder]: UIO[LiveUpdates[K, M]] = Hub.sliding[(K, M)](1024).map(LiveUpdates(_))
