package com.billding.platform.client

import org.scalajs.dom
import zio.json.*

import scala.util.Try

/** What a page keeps on this device (`localStorage`), never throwing: private browsing, a full
  * quota or storage turned off just mean nothing is kept, and a read finds nothing. (From
  * OpenSpaces' SafeStorage.)
  */
object Storage:
  private def storage: Option[dom.Storage] = Try(dom.window.localStorage).toOption.flatMap(Option(_))

  def get(key: String): Option[String] =
    storage.flatMap(s => Try(Option(s.getItem(key))).toOption.flatten)

  /** Whether this device keeps anything at all (not in some private modes). */
  def available: Boolean = storage.isDefined

  /** Whether it was kept, for a page that tells the person when it couldn't be (cb-bus). */
  def set(key: String, value: String): Boolean =
    storage.exists(s => Try(s.setItem(key, value)).isSuccess)

  def remove(key: String): Boolean =
    storage.exists(s => Try(s.removeItem(key)).isSuccess)

  /** Whether `key` holds exactly `value`, e.g. `Storage.is("muted", "true")`. */
  def is(key: String, value: String): Boolean = get(key).contains(value)

  /** `value` kept, or `key` removed for `None`. */
  def put(key: String, value: Option[String]): Unit = value.fold(remove(key))(set(key, _)): Unit

  /** A value kept as JSON; `None` if there's none or it no longer decodes. */
  def getJson[A: JsonDecoder](key: String): Option[A] = get(key).flatMap(_.fromJson[A].toOption)

  def setJson[A: JsonEncoder](key: String, value: A): Unit = set(key, value.toJson): Unit
