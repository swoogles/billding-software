package com.billding.platform.client

import com.raquo.laminar.api.L.HtmlElement
import com.raquo.airstream.state.Var
import org.scalajs.dom

import scala.concurrent.ExecutionContext.Implicits.global
import scala.scalajs.js
import scala.util.Try

/** The little sound a [[Burst]] makes: a rising pop, or a falling thud for a grey one. There are no
  * sound files; it's a short tone made on the spot. (From OpenSpaces' votes.)
  *
  * An app with bursts puts [[Pop.setting]] in its [[Settings]]: "Sound effects", on until turned
  * off, kept on this device. That also gets the sound ready ([[ready]]), so an app without the
  * switch stays silent.
  *
  * Browsers ask nothing, but play no sound until the person has tapped or typed. So each lifted
  * finger, click and key wakes it (the start of a touch isn't enough on an iPhone), and again if
  * the phone stopped it, as an iPhone does ("interrupted") when the app was in the background.
  */
object Pop:
  private val Key = "soundMuted"

  private val muted = Var(Storage.is(Key, "true"))

  /** "Sound effects" for an app's Settings, under its own heading. Turning it on plays one. */
  def setting: HtmlElement =
    ready
    Settings.section("Sound", Settings.toggle("Sound effects", muted.signal.map(!_), turn))

  private def turn(on: Boolean): Unit =
    muted.set(!on)
    Storage.set(Key, (!on).toString)
    if on then play()

  private var context = Option.empty[dom.AudioContext]

  /** The page's one audio context, made on the first gesture (or None where there's no Web Audio). */
  private def audio: Option[dom.AudioContext] =
    if context.isEmpty then context = Try(new dom.AudioContext()).toOption
    context

  private def running(ctx: dom.AudioContext): Boolean = ctx.state.toString == "running"

  /** Asks for sound, then does `next` if it was given. Being refused (no gesture yet) is normal. */
  private def wake(ctx: dom.AudioContext)(next: => Unit): Unit =
    Try(ctx.asInstanceOf[js.Dynamic].resume().asInstanceOf[js.Promise[Unit]].toFuture).foreach(_.foreach(_ => next))

  private var installed = false

  /** Listens, once per page, for the gestures that let a page make sound. */
  private lazy val ready: Unit =
    installed = true
    List("pointerup", "touchend", "click", "keydown").foreach { gesture =>
      dom.document.addEventListener(gesture, (_: dom.Event) =>
        if !muted.now() then audio.filterNot(running).foreach(wake(_)(())), useCapture = true)
    }

  /** One pop now, `pitch` times as high as usual. If sound has to be woken first and that takes
    * long, it's dropped: a pop out of nowhere is worse than none.
    */
  private[client] def play(tone: Burst.Tone = Burst.Warm, pitch: Double = 1): Unit =
    if installed && !muted.now() then
      audio.foreach { ctx =>
        if running(ctx) then sound(ctx, tone, pitch)
        else
          val asked = js.Date.now()
          wake(ctx)(if js.Date.now() - asked < 300 then sound(ctx, tone, pitch))
      }

  private def sound(ctx: dom.AudioContext, tone: Burst.Tone, pitch: Double): Unit =
    Try {
      val (from, to) = tone match
        case Burst.Tone.Warm => (600.0, 800.0)
        case Burst.Tone.Grey => (400.0, 300.0)
      val now    = ctx.currentTime
      val note   = ctx.createOscillator()
      val volume = ctx.createGain()
      note.`type` = "sine"
      note.frequency.setValueAtTime(from * pitch, now)
      note.frequency.exponentialRampToValueAtTime(to * pitch, now + 0.08)
      volume.gain.setValueAtTime(0.15, now)
      volume.gain.exponentialRampToValueAtTime(0.01, now + 0.12)
      note.connect(volume)
      volume.connect(ctx.destination)
      note.start(now)
      note.stop(now + 0.12)
    }.failed.foreach(e => dom.console.warn(s"No sound effect: ${e.getMessage}"))
