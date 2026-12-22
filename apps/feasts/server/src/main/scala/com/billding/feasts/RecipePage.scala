package com.billding.feasts

import com.billding.platform.hosting.PublicWeb.Problem
import com.billding.platform.hosting.PublicWeb
import com.billding.platform.text.*
import org.jsoup.Jsoup
import org.jsoup.nodes.{Document, TextNode}
import zio.*
import zio.json.*
import zio.json.ast.Json

import java.io.ByteArrayInputStream
import java.net.URI
import scala.jdk.CollectionConverters.*
import scala.util.Try

/** A problem worth telling the person about, with what to do instead. `upstream` is what the site
  * itself did (for the log, not the person).
  */
final case class PageError(status: Int, message: String, upstream: String = "") extends Exception(message, null, false, false)

/** A fetched recipe page, boiled down to what the LLM needs to read. "structured" is the site's own
  * schema.org recipe data (often there even when the page asks for a subscription); "text" is the
  * page's visible words.
  */
final case class RecipePageText(url: String, host: String, source: String, content: String)

/** Ported from the original app's Netlify function. */
object RecipePage:
  private val Screenshots = "Take screenshots of the recipe instead and use Import from photos."
  private val NotARecipe  = "That NYT page isn't a recipe. Open the recipe itself and share or copy its link."
  private val NytRefused  =
    "NYT Cooking would not let the app open this recipe. It may need a subscriber sign-in, or NYT may be turning away the app's server. Open it in the NYT Cooking app, screenshot the ingredients and steps, and use Import from photos."

  private def isNyt(host: String) = host == "nytimes.com" || host.endsWith(".nytimes.com")

  private def signIn(host: String) =
    if isNyt(host) then
      "This NYT Cooking recipe needs a subscriber sign-in, which the app does not have. Open it in the NYT Cooking app, screenshot the ingredients and steps, and use Import from photos."
    else s"$host only shows this recipe after signing in or subscribing, which the app cannot do. $Screenshots"

  private def nytVerdict(host: String, path: String, refused: Boolean = false) =
    if !"""/recipes/\d""".r.findFirstIn(path).isDefined then NotARecipe else if refused then NytRefused else signIn(host)

  private val MaxHtml      = 5_000_000
  private val MaxText      = 60_000
  private val FetchTimeout = 12.seconds
  // Sites serve their normal page to a normal phone browser.
  private val UserAgent =
    "Mozilla/5.0 (Linux; Android 14; Pixel 8) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/130.0.0.0 Mobile Safari/537.36"
  private val Headers =
    Map("User-Agent" -> UserAgent, "Accept" -> "text/html,application/xhtml+xml", "Accept-Language" -> "en-US,en;q=0.9")

  private def bareHost(uri: URI) = PublicWeb.host(uri)

  private val orScreenshots = s"${Screenshots.head.toLower}${Screenshots.tail}"

  /** What to tell the person when the page can't be fetched. */
  private def told(problem: Problem): PageError = problem match
    case Problem.NotALink               => PageError(400, "That doesn't look like a web address. Copy the whole link and try again.")
    case Problem.NotWeb                 => PageError(400, "Only web links (http or https) can be imported.")
    case Problem.NotPublic              => PageError(400, "That link does not point to a public website.")
    case Problem.NoSuchSite(host)       => PageError(422, s"Could not find $host. Check the link is complete and try again.")
    case Problem.TookTooLong(host)      => PageError(504, s"$host took too long to respond. Try again, or $orScreenshots")
    case Problem.Unreachable(host)      => PageError(422, s"Could not open $host. Check the link is complete and try again.")
    case Problem.TooManyRedirects(host) => PageError(422, s"$host kept redirecting. $Screenshots")
    case Problem.BrokenRedirect(host)   => PageError(422, s"$host sent a broken redirect. $Screenshots")

  def load(raw: String): IO[PageError, RecipePageText] =
    for
      start          <- PublicWeb.check(raw).mapError(told)
      host            = bareHost(start)
      res            <- PublicWeb.get(start.toString, Headers, FetchTimeout).mapError(told)
      finalUri        = res.uri
      status          = res.status
      finalHost       = bareHost(finalUri)
      finalPath       = Option(finalUri.getPath).getOrElse("")
      upstream        = s"HTTP $status from $finalHost$finalPath${if finalHost != host then s" (redirected from $host)" else ""}"
      fail            = (s: Int, m: String) => res.close *> ZIO.fail(PageError(s, m, upstream))
      _              <- fail(422, s"$host says that page does not exist. Check the link and try again.").when(status == 404 || status == 410)
      _              <- fail(422, signIn(host)).when(status == 401 || status == 402)
      _              <- fail(422,
                          if isNyt(host) then nytVerdict(host, finalPath, refused = true)
                          else s"$host would not let the app read this page; some sites block anything that is not a person's browser. $Screenshots"
                        ).when(status == 403 || status == 429)
      _              <- fail(502, s"$host had a problem showing that page (error $status). Try again later, or $orScreenshots")
                          .when(status < 200 || status >= 300)
      contentType     = res.header("content-type").getOrElse("")
      _              <- fail(422, "That link is not a web page (it might be a PDF or image). Use Import from photos for those.")
                          .when(contentType.nonEmpty && !"(?i)html|xml".r.findFirstIn(contentType).isDefined)
      // Redirected to a login page rather than the recipe.
      _              <- fail(422, signIn(host)).when(
                          """^(myaccount|accounts|login|auth)\.""".r.findFirstIn(finalHost).isDefined ||
                            """(?i)/(login|signin|sign-in|subscribe)\b""".r.findFirstIn(finalPath).isDefined
                        )
      bytes          <- res.read(MaxHtml)
                          .orElseFail(PageError(502, s"Could not read the page from $host. Try again."))
      charset         = """(?i)charset=([^;\s]+)""".r.findFirstMatchIn(contentType).map(_.group(1).replace("\"", ""))
      doc            <- ZIO.attempt(Jsoup.parse(ByteArrayInputStream(bytes), charset.orNull, finalUri.toString))
                          .orElseFail(PageError(502, s"Could not read the page from $host. Try again."))
      page           <- structured(doc) match
                          case Some(data) => ZIO.succeed(RecipePageText(start.toString, host, "structured", data))
                          // NYT published full recipe data on the free recipe tested, so a page of
                          // theirs without it most likely needs a subscriber.
                          case None if isNyt(host) => ZIO.fail(PageError(422, nytVerdict(host, finalPath)))
                          case None =>
                            val words = visibleText(doc)
                            if words.length < 300 then
                              ZIO.fail(PageError(422, s"There is almost no readable text on that $host page. It may need a sign-in or only work inside a browser. $Screenshots"))
                            else ZIO.succeed(RecipePageText(start.toString, host, "text", words))
    yield page

  // ---- schema.org Recipe ----

  private def recipesIn(node: Json): List[Map[String, Json]] = node match
    case Json.Arr(items) => items.toList.flatMap(recipesIn)
    case Json.Obj(fields) =>
      val m = fields.toMap
      val types = m.get("@type") match
        case Some(Json.Str(t))   => List(t)
        case Some(Json.Arr(ts)) => ts.toList.collect { case Json.Str(t) => t }
        case _                   => Nil
      (if types.contains("Recipe") then List(m) else Nil) ++ fields.toList.flatMap((_, v) => recipesIn(v))
    case _ => Nil

  private def many(j: Option[Json]): List[Json] = j match
    case Some(Json.Arr(items)) => items.toList
    case Some(Json.Null) | None => Nil
    case Some(other)           => List(other)

  /** Recipe data sometimes carries markup and HTML entities inside its strings. */
  private def text(j: Option[Json]): String = j match
    case Some(Json.Str(s)) => Jsoup.parseBodyFragment(s).text().squished
    case _                 => ""

  /** Instructions come as strings, HowToSteps, or HowToSections of steps. */
  private def instructions(j: Option[Json]): List[String] = many(j).flatMap {
    case s: Json.Str => List(text(Some(s))).filter(_.nonEmpty)
    case Json.Obj(fields) =>
      val m = fields.toMap
      if m.contains("itemListElement") then
        val inner   = instructions(m.get("itemListElement"))
        val heading = text(m.get("name"))
        if heading.nonEmpty && inner.nonEmpty then s"$heading:" :: inner else inner
      else List(Some(text(m.get("text"))).filter(_.nonEmpty).getOrElse(text(m.get("name")))).filter(_.nonEmpty)
    case _ => Nil
  }

  private def names(j: Option[Json]): String =
    many(j).map {
      case Json.Str(s)      => s
      case Json.Obj(fields) => text(fields.toMap.get("name"))
      case _                => ""
    }.filter(_.nonEmpty).mkString(", ")

  /** Only a complete recipe counts; a paywalled page's teaser doesn't. */
  private def structured(doc: Document): Option[String] =
    doc.select("script[type=application/ld+json]").asScala.iterator
      .flatMap(s => s.data().fromJson[Json].toOption)
      .flatMap(recipesIn)
      .flatMap { r =>
        val ingredients = many(r.get("recipeIngredient")).map(i => text(Some(i))).filter(_.nonEmpty)
        val steps       = instructions(r.get("recipeInstructions"))
        Option.when(ingredients.nonEmpty && steps.nonEmpty)(
          Json.Obj(
            "name"               -> Json.Str(text(r.get("name"))),
            "author"             -> Json.Str(names(r.get("author"))),
            "description"        -> Json.Str(text(r.get("description"))),
            "recipeYield"        -> Json.Str(many(r.get("recipeYield")).map {
              case Json.Str(s) => s
              case other       => other.toJson
            }.mkString(", ")),
            "recipeIngredient"   -> Json.Arr(ingredients.map(Json.Str(_))*),
            "recipeInstructions" -> Json.Arr(steps.map(Json.Str(_))*),
            "recipeCategory"     -> Json.Str(names(r.get("recipeCategory"))),
            "keywords"           -> Json.Str(r.get("keywords") match
              case Some(Json.Str(k)) => k
              case other             => names(other)
            ),
          ).toJsonPretty
        )
      }
      .nextOption()

  // ---- visible text ----

  private val Hidden = "script, style, noscript, svg, template, iframe, head"
  private val Blocks =
    "p, li, h1, h2, h3, h4, h5, h6, div, tr, section, article, header, footer, figcaption, caption, dt, dd, blockquote, pre"

  /** The page's readable text, one line per paragraph, list item or heading. */
  private def visibleText(doc: Document): String =
    doc.select(Hidden).remove()
    doc.select("br").asScala.foreach(_.replaceWith(TextNode("\n")))
    doc.select(Blocks).asScala.foreach(_.appendText("\n"))
    doc.select("td, th").asScala.foreach(_.appendText(" "))
    Option(doc.body()).fold("")(_.wholeText())
      .replaceAll("""[ \t\f\u000B\r]+""", " ")
      .replaceAll("""\s*\n\s*""", "\n")
      .trim
      .take(MaxText)

  /** The LLM said the page didn't hold the whole recipe: say so in the person's terms. */
  def unavailableMessage(host: String, reason: String): String =
    if """(?i)sign|log ?in|subscri|paywall|member|account|join|regist|premium|paid""".r.findFirstIn(reason).isDefined then signIn(host)
    else s"Could not find the whole recipe on that $host page ($reason). $Screenshots"
