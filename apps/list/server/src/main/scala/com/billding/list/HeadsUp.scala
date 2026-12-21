package com.billding.list

import com.billding.platform.hosting.AppContext
import com.billding.platform.push.{Pusher, PushSubscriptions, Vault, WebPush}
import zio.*

import javax.sql.DataSource

/** The "someone's shopping" heads-up (Decision 14): starting a trip sends one payload-free push
  * to everyone else with a List push subscription, at most once per trip. The wording is fixed in
  * List's `WebApp` ([[HeadsUp.Notice]]): no item, store or name leaves the server.
  *
  * `allowed` drops people who no longer hold List (the grant was taken away after they subscribed).
  */
final class HeadsUp(val publicKey: String, pusher: Pusher, allowed: String => UIO[Boolean]):
  def subscriptions: PushSubscriptions = pusher.subscriptions

  /** For a trip `starter` just started: the heads-up to the rest, once (`claim` says whether this
    * is the first time for the trip). In the background, so starting a trip never waits on it.
    */
  def tripStarted(starter: String, claim: Task[Boolean]): UIO[Unit] =
    claim.flatMap { first =>
      ZIO.when(first) {
        for
          owners <- subscriptions.all.map(_.map(_._1).toSet - starter)
          to     <- ZIO.filter(owners)(allowed)
          sent   <- pusher.push(to)
          _      <- ZIO.logInfo(s"Heads-up sent to $sent") @@ ZIOAspect.annotated("stage" -> "list-heads-up", "app" -> "list")
        yield ()
      }
    }.catchAllCause(cause =>
      ZIO.logWarningCause("List heads-up failed", cause) @@ ZIOAspect.annotated("stage" -> "list-heads-up", "app" -> "list")
    ).forkDaemon.unit

object HeadsUp:
  val Notice = "Someone's heading to the store: add anything now"

  /** List's heads-up, or None (logged with stage list-config) if its keys can't be had. The keys
    * are sealed with a vault derived from AUTH_SIGNING_KEY ([[Vault.derived]]), so this needs no
    * setting of its own; if that key is ever replaced, new keys are made and people turn the
    * heads-up on again.
    */
  def start(ds: DataSource, context: AppContext): UIO[Option[HeadsUp]] =
    Vault.derived(context.env, "list") match
      case None => context.warn("List's shopping heads-up is off: AUTH_SIGNING_KEY isn't base64 of 32+ bytes.").as(None)
      case Some(vault) =>
        WebPush.load(ds, "list", vault, context.publicUrl, replaceUnreadable = true)
          .map(push => Some(HeadsUp(push.publicKey, Pusher(PushSubscriptions(ds, "list", vault), push.send, "list"), context.hasGrant)))
          .catchAllCause(cause =>
            (ZIO.logWarningCause("List's shopping heads-up is off: its push keys couldn't be loaded.", cause)
              @@ ZIOAspect.annotated("stage" -> "list-config", "app" -> "list")).as(None))
