package com.billding.platform.client

import com.billding.platform.text.*
import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom
import scala.concurrent.Future
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js
import scala.scalajs.js.Thenable.Implicits.*
import scala.util.{Failure, Success, Try}

/** An optional device picker alongside manual entry. The caller reviews and saves the selection. */
object ContactPicker:
  private trait Contact extends js.Object:
    val name: js.UndefOr[js.Array[String]]
    val tel: js.UndefOr[js.Array[String]]

  private def values(field: js.UndefOr[js.Array[String]]): List[String] =
    field.toOption.toList.flatMap(_.toList).flatMap(_.nonBlank).distinct

  def apply(fill: (String, String) => Unit): Option[HtmlElement] =
    val contacts = dom.window.navigator.asInstanceOf[js.Dynamic].contacts
    Option.when(!js.isUndefined(contacts) && contacts != null && js.typeOf(contacts.select) == "function" && dom.window.top == dom.window) {
      val picking = Var(false)
      val detail = Var(Option.empty[HtmlElement])

      def show(contact: Contact): Unit =
        val name = values(contact.name).headOption.getOrElse("")
        def choose(number: String): Unit =
          detail.set(None)
          fill(name, number)
        values(contact.tel) match
          case Nil if name.isEmpty =>
            detail.set(Some(Text.hint(role := "status", "No details were shared. Choose another contact or enter them below.")))
          case Nil =>
            choose("")
            detail.set(Some(Text.hint(role := "status", "No phone number was shared. Enter one below.")))
          case number :: Nil => choose(number)
          case numbers =>
            detail.set(Some(div(
              Text.hint(if name.isEmpty then "Choose a number" else s"Choose a number for $name"),
              Actions(numbers.map(n => Button(n, onClick --> (_ => choose(n))))),
            )))

      def failed(): Unit =
        detail.set(Some(Text.hint(role := "status", "Couldn’t open contacts. Enter the details below.")))

      def pick(): Unit =
        picking.set(true)
        // Call directly from the tap while the browser still has user activation.
        val request = Try(contacts.select(js.Array("name", "tel"), js.Dynamic.literal(multiple = false))
          .asInstanceOf[js.Promise[js.Array[Contact]]].toFuture)
        Future.fromTry(request).flatten.onComplete { result =>
          picking.set(false)
          result match
            case Success(selected) => selected.headOption.foreach(show)
            case Failure(js.JavaScriptException(e: dom.DOMException)) if e.name == "AbortError" => ()
            case Failure(_) => failed()
        }

      div(Button("Choose from contacts", disabled <-- picking.signal, onClick --> (_ => pick())),
        child.maybe <-- detail.signal)
    }
