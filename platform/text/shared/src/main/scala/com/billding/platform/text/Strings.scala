package com.billding.platform.text

/** The small things every app does to what people type, in the browser and on the server:
  * `import com.billding.platform.text.*`.
  */
extension (s: String)
  /** Trimmed, or None when there's nothing but whitespace: `name.nonBlank.toRight("Give it a name.")`.
    * For a list, `lines.flatMap(_.nonBlank)`.
    */
  def nonBlank: Option[String] = Some(s.trim).filter(_.nonEmpty)

  /** Trimmed, with every run of whitespace (new lines too) made one space. */
  def squished: String = s.trim.replaceAll("\\s+", " ")

  /** The words between the whitespace; none for a blank string. */
  def words: List[String] = s.trim.split("\\s+").toList.filter(_.nonEmpty)

  /** Lowercase, with accents dropped, for comparing and searching: "jalapeno" finds "Jalapeño". */
  def folded: String =
    // Combining accents, by range: Scala.js can't use \p{M} without targeting ES2018.
    Platform.nfd(s).replaceAll("[̀-ͯ]", "").toLowerCase

extension (s: Option[String])
  /** Trimmed, and None when that leaves nothing: a setting, a header or an optional field. */
  def nonBlank: Option[String] = s.flatMap(_.nonBlank)

/** Whether something matches what was typed in a search box, whatever the case or accents. A blank
  * query matches everything.
  */
object Search:
  /** The query, as it was typed, is somewhere in one of the fields. */
  def phrase(query: String)(fields: String*): Boolean =
    val wanted = query.trim.folded
    wanted.isEmpty || fields.exists(_.folded.contains(wanted))

  /** Every word of the query is somewhere in the fields, in any order. */
  def allWords(query: String)(fields: String*): Boolean =
    val text = fields.mkString("\n").folded
    query.folded.words.forall(text.contains)

/** Whether text is shaped like an email address (it may still not exist). */
object EmailAddress:
  /** A first name from an email address: "jane.doe@…" is "Jane". The address itself if there's no
    * name in it.
    */
  def firstName(email: String): String =
    val first = email.takeWhile(_ != '@').split("[._+-]").headOption.getOrElse("").filter(_.isLetterOrDigit)
    if first.isEmpty then email else first.capitalize

  private val Shape = "[^@\\s,]+@[^@\\s,]+\\.[^@\\s,]+".r

  def looksValid(s: String): Boolean = Shape.matches(s.trim)

/** Text put into HTML by hand, for pages drawn on the server. */
object Html:
  /** Safe as an element's text and inside a quoted attribute. */
  def escape(s: String): String =
    s.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;").replace("\"", "&quot;").replace("'", "&#39;")

extension (env: Map[String, String])
  /** An environment variable, trimmed; None when it's missing or blank. */
  def setting(name: String): Option[String] = env.get(name).flatMap(_.nonBlank)
