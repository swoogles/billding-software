package com.billding.feasts

import com.raquo.laminar.api.L.*
import org.scalajs.dom
import zio.json.*

import scala.util.Try

/** The recipes someone is cooking right now, and the step they're on in each, so they can hop
  * between dishes and come back to the same place. Kept on this phone only: what one person is
  * cooking isn't everyone's.
  */
object Cooking:
  final case class Dish(id: String, title: String, slide: Int = 0) derives JsonCodec

  private val Key = "ff-cooking"

  private def read(): List[Dish] =
    Try(Option(dom.window.localStorage.getItem(Key))).toOption.flatten
      .flatMap(_.fromJson[List[Dish]].toOption)
      .getOrElse(Nil)

  val now: Var[List[Dish]] = Var(read())

  // Another tab cooking too.
  dom.window.addEventListener("storage", (e: dom.StorageEvent) => if e.key == Key then now.set(read()))

  private def save(next: List[Dish]): Unit =
    now.set(next)
    Try(dom.window.localStorage.setItem(Key, next.toJson))

  def start(id: String, title: String): Unit =
    val list = now.now()
    list.find(_.id == id) match
      case Some(d) => if d.title != title then save(list.map(x => if x.id == id then x.copy(title = title) else x))
      case None    => save(list :+ Dish(id, title))

  def stop(id: String): Unit = save(now.now().filterNot(_.id == id))

  def slideOf(id: String): Int = now.now().find(_.id == id).fold(0)(_.slide)

  def remember(id: String, slide: Int): Unit =
    if now.now().exists(d => d.id == id && d.slide != slide) then save(now.now().map(d => if d.id == id then d.copy(slide = slide) else d))
