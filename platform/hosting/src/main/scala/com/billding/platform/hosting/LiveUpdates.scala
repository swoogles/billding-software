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
    */
  def watch(key: K, hello: M): UIO[Response] =
    Handler.webSocket { channel =>
      ZIO.scoped {
        hub.subscribe.flatMap { messages =>
          def send(m: M) = channel.send(Read(WebSocketFrame.text(m.toJson)))
          val out   = send(hello) *> messages.take.flatMap((k, m) => send(m).when(k == key)).forever
          val beats = (channel.send(Read(WebSocketFrame.text(LiveUpdates.Beat))) *> ZIO.sleep(LiveUpdates.BeatEvery)).forever
          val in    = channel.receiveAll(_ => ZIO.unit)
          out.race(beats).race(in)
        }
      }
    }.toResponse

object LiveUpdates:
  /** Known to platform/client's `LiveUpdates` too. */
  val Beat                = "ping"
  val BeatEvery: Duration = 10.seconds

  /** A sliding hub: a page that can't keep up loses the oldest messages, never the server. Messages
    * say "this changed", so a newer one covers an older one.
    */
  def make[K, M: JsonEncoder]: UIO[LiveUpdates[K, M]] = Hub.sliding[(K, M)](1024).map(LiveUpdates(_))
