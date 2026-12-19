package com.billding.platform.client

import com.raquo.laminar.api.L.{*, given}

/** Undo for anything edited on a page: `remember` what's about to change, `undo` gets it back. */
final class History[A](limit: Int = 100):
  private val past = Var(List.empty[A])

  def remember(a: A): Unit = past.update(p => (a :: p).take(limit))
  def undo(): Option[A] =
    val top = past.now().headOption
    top.foreach(_ => past.update(_.drop(1)))
    top
  def clear(): Unit = past.set(Nil)

  val canUndo: Signal[Boolean] = past.signal.map(_.nonEmpty)
