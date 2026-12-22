package com.billding.platform.client

import org.scalajs.dom

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future
import scala.scalajs.js
import scala.util.Try

/** Passing something on: the phone's share sheet where there is one, else the clipboard. */
object Share:
  /** What happened. Shared: the share sheet opened (whether they sent it isn't told). */
  enum Outcome:
    case Shared, Copied, Refused

  private def nav = dom.window.navigator.asInstanceOf[js.Dynamic]

  /** Whether this browser has a share sheet. */
  def supported: Boolean = !js.isUndefined(nav.share)

  /** Opens the share sheet. Call it from a tap, and only when `supported`. */
  def sheet(title: String, url: String = "", text: String = ""): Unit =
    val what = js.Dynamic.literal(title = title)
    if url.nonEmpty then what.updateDynamic("url")(url)
    if text.nonEmpty then what.updateDynamic("text")(text)
    // Cancelling the share sheet rejects the promise: nothing to report.
    nav.share(what).asInstanceOf[js.Promise[Unit]].toFuture.failed.foreach(_ => ())

  /** Puts `text` on the clipboard; false where there's no clipboard or it's refused. */
  def copy(text: String): Future[Boolean] =
    if js.isUndefined(nav.clipboard) then Future.successful(false)
    else Try(dom.window.navigator.clipboard.writeText(text).toFuture).fold(Future.failed, identity).map(_ => true).recover(_ => false)

  /** Copies `text`, or shows it selected, to copy by hand, where the clipboard won't take it. */
  def copyOrShow(text: String, prompt: String = "Copy this link to share it:"): Future[Boolean] =
    copy(text).map { done =>
      if !done then dom.window.prompt(prompt, text): Unit
      done
    }

  /** The share sheet, or else the link (the text, when there's no link) on the clipboard. */
  def apply(title: String, url: String = "", text: String = ""): Future[Outcome] =
    if supported then
      sheet(title, url, text)
      Future.successful(Outcome.Shared)
    else copy(if url.nonEmpty then url else text).map(if _ then Outcome.Copied else Outcome.Refused)
