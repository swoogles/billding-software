package com.billding.platform.hosting

import zio.*

import java.util.concurrent.atomic.AtomicReference

/** Something one app makes when its routes start and another app in the same host reads in-process,
  * e.g. List's Groceries for Feasts, or School's menus for TRMNL. The host starts apps side by
  * side, so a reader right after a deploy may ask before the owner is up: [[get]] waits a while.
  * The newest start wins.
  */
final class Running[A]:
  private val current = AtomicReference(Option.empty[A])

  /** Called by the owning app once it's up. */
  def started(a: A): UIO[Unit] = ZIO.succeed(current.set(Some(a)))

  /** The running one, waiting up to `patience` for it; None when its app didn't start. */
  def get(patience: Duration = 15.seconds): UIO[Option[A]] =
    ZIO.succeed(current.get).repeat(Schedule.spaced(100.millis) && Schedule.recurUntil[Option[A]](_.isDefined))
      .map(_._2).timeout(patience).map(_.flatten)
