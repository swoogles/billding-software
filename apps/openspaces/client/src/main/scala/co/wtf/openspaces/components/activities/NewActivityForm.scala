package co.wtf.openspaces.components.activities

import org.scalajs.dom
import java.time.LocalDateTime
import java.time.format.DateTimeFormatter
import scala.scalajs.js

/** Helpers for an activity's date-and-time field. */
object NewActivityForm:
  @js.native
  private trait ShowPickerCapable extends js.Object:
    def showPicker(): Unit = js.native

  private val dateTimeInputFormat = DateTimeFormatter.ofPattern("yyyy-MM-dd'T'HH:mm")

  def parseLocalDateTime(raw: String): Option[LocalDateTime] =
    scala.util.Try(LocalDateTime.parse(raw.trim, dateTimeInputFormat)).toOption

  def showNativePicker(input: dom.html.Input): Unit =
    try
      input.asInstanceOf[ShowPickerCapable].showPicker()
    catch
      case _: Throwable =>
        try input.click()
        catch case _: Throwable => ()
        input.focus()
