package com.billding.santa

import com.billding.platform.db.{Database, DbSettings}
import com.billding.platform.hosting.{Access, AppContext, HostedApp, SignedInUser}
import com.billding.platform.mail.{Mailer, SmtpSettings}
import com.billding.platform.pwa.WebApp
import zio.*
import zio.http.*
import zio.json.*

import java.time.{Year, ZoneId}
import java.util.UUID
import scala.util.Try

/** Secret Santa, at santa.<domain>: gift exchanges that draw names, email each giver their
  * person, and keep the year's draw so people can write wish lists, see their recipient's, and
  * mark gifts bought, while the organizer sees who is behind (never who has whom).
  *
  * Anyone signed in can open it and sees only the exchanges they're in; starting an exchange is
  * for the site's admins only, for now.
  */
object SantaApp extends HostedApp:
  val name      = "santa"
  val subdomain = "santa"
  override val title       = "Secret Santa"
  override val description = "Draw names, share wish lists, and know who's still shopping"
  // Starting an exchange is for the site's admins only, for now, so a grant adds nothing here.
  val access    = Access.SignedIn

  val Schema = "secret_santa"

  val web = WebApp(
    folder          = "santa",
    name            = "Secret Santa",
    shortName       = "Santa",
    description     = "Draw names, share wish lists, and know who's still shopping.",
    themeColor      = "#9b2335",
    backgroundColor = "#fbf7f2",
  )

  /** Set once the app is up: who the app knows, for email sign-in. */
  @volatile private var known: Option[SantaStore] = None

  /** Anyone listed in an exchange may get an email sign-in link (family without Google included). */
  override def welcomesByEmail(email: String, path: String): UIO[Boolean] =
    known.fold(ZIO.succeed(false))(_.knows(Members.normalizeEmail(email)).orElseSucceed(false))

  /** Christmas is counted on Mountain time. */
  val Zone: ZoneId = ZoneId.of("America/Denver")

  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] =
    val local = isLocal(context)
    for
      settings <- ZIO.fromEither(DbSettings.fromEnv(sys.env)).mapError(configError).tapError(logConfigError)
      smtp     <- ZIO.fromEither(SmtpSettings.fromEnv(sys.env)).mapError(configError).tapError(logConfigError)
      spacing  <- ZIO.fromEither(SantaConfig.spacing(sys.env)).mapError(configError).tapError(logConfigError)
      mailer    = smtp.map(Mailer.Smtp(_)).orElse(Option.when(local)(Mailer.Log))
      _        <- ZIO.when(mailer.isEmpty)(
                    ZIO.logWarning("Secret Santa can't send email: AUTH_SMTP_USER/AUTH_SMTP_PASSWORD are not set, so drawing names is off")
                      @@ ZIOAspect.annotated("stage" -> "santa-config", "app" -> "santa")
                  )
      pool     <- Database.pool(settings.inSchema(Schema))
      _        <- Database.migrate(pool, Schema)
      routes   <- build(SantaStore(pool), mailer, context.publicUrl, spacing)
    yield routes

  /** The routes, with the letter sender running in the background for as long as the scope. */
  def build(store: SantaStore, mailer: Option[Mailer], appUrl: String, spacing: SantaConfig.Spacing): ZIO[Scope, Nothing, Routes[Any, Response]] =
    for
      _      <- ZIO.succeed { known = Some(store) }
      wake   <- Queue.sliding[Unit](1)
      sender  = mailer.map(Sender(store, _, appUrl, spacing, wake))
      _      <- ZIO.foreachDiscard(sender)(_.run.forkScoped)
    yield Api(store, mailer, sender, appUrl).routes

  private def isLocal(context: AppContext) =
    val host = java.net.URI(context.publicUrl).getHost
    host == "localhost" || host.endsWith(".localhost") || host == "127.0.0.1"

  private def configError(problem: String) = IllegalStateException(s"Secret Santa settings: $problem")
  private def logConfigError(e: Throwable)  = ZIO.logError(e.getMessage) @@ ZIOAspect.annotated("stage" -> "santa-config", "app" -> "santa")

final class Api(store: SantaStore, mailer: Option[Mailer], sender: Option[Sender], appUrl: String):
  import SantaApp.web
  import SantaStore.*

  private def error(status: Status, message: String) = Response.json(Map("error" -> message).toJson).status(status)
  private def ok[A: JsonEncoder](a: A)               = Response.json(a.toJson)

  private final case class Refused(response: Response) extends Exception

  /** Runs a request for the signed-in person, turning failures into replies and logging the
    * unexpected ones with the stage they failed at.
    */
  private def as(stage: String, request: Request)(f: String => Task[Response]): UIO[Response] =
    SignedInUser.email(request).map(Members.normalizeEmail) match
      case None => ZIO.succeed(error(Status.Unauthorized, "Sign in first."))
      case Some(email) =>
        f(email).catchAll {
          case Refused(response) => ZIO.succeed(response)
          case NotYours          => ZIO.succeed(error(Status.NotFound, "That isn't one of yours."))
          case AlreadyDrawn      => ZIO.succeed(error(Status.Conflict, "Names were already drawn for that year."))
          case e =>
            (ZIO.logErrorCause(s"Secret Santa request failed: ${e.getMessage}", Cause.fail(e)) @@ ZIOAspect.annotated("stage" -> stage, "app" -> "santa"))
              .as(error(Status.InternalServerError, "Something went wrong. Try again."))
        }

  private def body[A: JsonDecoder](request: Request): Task[A] =
    request.body.asString.flatMap(text => ZIO.fromEither(text.fromJson[A]).mapError(_ => Refused(error(Status.BadRequest, "That request didn't make sense."))))

  private def id(raw: String): Task[UUID] =
    ZIO.fromOption(Try(UUID.fromString(raw)).toOption).orElseFail(Refused(error(Status.NotFound, "Not found.")))

  private def refuse(status: Status, message: String) = ZIO.fail(Refused(error(status, message)))

  /** The exchange, if `email` organizes it; otherwise a 404 (not a 403, so ids say nothing). */
  private def organizing(email: String, exchange: UUID) =
    store.organized(email, exchange).someOrFail(Refused(error(Status.NotFound, "That isn't one of yours.")))

  private def thisYear = Clock.instant.map(i => Year.from(i.atZone(SantaApp.Zone)).getValue)
  private def today    = Clock.instant.map(i => i.atZone(SantaApp.Zone).toLocalDate)

  /** Refuses changes to a draw whose season ended on Christmas Day. */
  private def stillOpen(draw: UUID): Task[Unit] =
    for
      year <- store.drawYear(draw)
      now  <- today
      _    <- refuse(Status.Conflict, year.fold("")(y => s"The $y Secret Santa ended on Christmas Day.")).when(year.exists(Seasons.ended(_, now)))
    yield ()

  /** Sends one email now, in the background; a failure is logged, never shown as the request's. */
  private def tell(stage: String, to: String, subject: String, text: String): UIO[Unit] =
    ZIO.foreachDiscard(mailer)(m =>
      m.sendAs("Santa", to, subject, text)
        .tapError(e => ZIO.logWarning(s"Email not sent: ${e.getMessage}") @@ ZIOAspect.annotated("stage" -> stage, "app" -> "santa"))
        .ignore.forkDaemon
    )

  private def home(request: Request) = as("santa-home", request) { email =>
    today.flatMap(store.home(email, _)).map(exchanges => ok(Home(email, SignedInUser.isAdmin(request), exchanges)))
  }

  private def saveWishes(raw: String, request: Request) = as("santa-wishes", request) { email =>
    for
      draw <- id(raw)
      in    <- body[SaveWishes](request)
      saved <- wishesSaved(draw, email, in.wishes)
    yield ok(saved)
  }

  /** The organizer saving someone's wish list for them (from wherever they posted it), exactly as
    * if they'd saved it: their Santa is told the first time it has something in it.
    */
  private def saveWishesFor(raw: String, request: Request) = as("santa-wishes-for", request) { email =>
    for
      draw      <- id(raw)
      organizer <- store.drawOrganizer(draw)
      _         <- refuse(Status.NotFound, "That isn't one of yours.").unless(organizer.contains(email))
      in        <- body[WishesFor](request)
      saved     <- wishesSaved(draw, Members.normalizeEmail(in.email), in.wishes)
      _         <- ZIO.logInfo(s"The organizer saved a wish list for someone (changed: ${saved.changed})") @@ ZIOAspect.annotated("stage" -> "santa-wishes-for", "app" -> "santa")
    yield ok(saved)
  }

  private def wishesSaved(draw: UUID, receiver: String, wishes: String): Task[WishesSaved] =
    for
      _      <- stillOpen(draw)
      _      <- refuse(Status.BadRequest, "That's a very long list. Keep it under 4,000 characters.").when(wishes.length > 4000)
      change <- store.saveWishes(receiver, draw, wishes)
      result <- change match
                  case WishesChange.Unchanged => ZIO.succeed(WishesSaved(changed = false, santaTold = false))
                  case WishesChange.Saved(toTell) =>
                    ZIO.foreachDiscard(toTell) { t =>
                      if t.first then
                        tell("santa-wishes-in", t.giver, s"Secret Santa: ${t.receiverName}'s wish list is in",
                          s"""Hi ${t.giverName},
                             |
                             |${t.receiverName} just wrote their wish list. See it at $appUrl.
                             |
                             |Santa""".stripMargin)
                      else
                        tell("santa-wishes-updated", t.giver, s"Secret Santa: ${t.receiverName} updated their wish list",
                          s"""Hi ${t.giverName},
                             |
                             |${t.receiverName} changed their wish list. See what's new at $appUrl.
                             |
                             |Santa""".stripMargin)
                    }.as(WishesSaved(changed = true, santaTold = toTell.isDefined))
    yield result

  private def saveBought(raw: String, request: Request) = as("santa-bought", request) { email =>
    for
      draw <- id(raw)
      _    <- stillOpen(draw)
      in   <- body[SaveBought](request)
      _    <- store.saveBought(email, draw, in.bought)
    yield ok(Ok())
  }

  private def create(request: Request) = as("santa-create", request) { email =>
    for
      _  <- refuse(Status.Forbidden, "Only the site's admins can start a gift exchange for now.").unless(SignedInUser.isAdmin(request))
      in <- body[NewExchange](request)
      _  <- refuse(Status.BadRequest, "Give it a name.").when(in.name.trim.isEmpty || in.name.length > 100)
      id <- store.createExchange(email, in.name.trim, in.budget.trim.take(40))
      _  <- ZIO.logInfo("Gift exchange started") @@ ZIOAspect.annotated("stage" -> "santa-create", "app" -> "santa")
    yield ok(Created(id.toString))
  }

  private def organizer(raw: String, request: Request) = as("santa-organizer", request) { email =>
    for
      exchange               <- id(raw)
      found                  <- organizing(email, exchange)
      (name, budget, members) = found
      draws                  <- today.flatMap(store.statuses(exchange, _))
      year                   <- thisYear
      never                  <- store.neverPairs(exchange)
      previous               <- store.previousPairs(exchange, year)
    yield ok(Organizer(exchange.toString, name, budget, members, draws, Letters.list, mailer.isDefined, year, never, previous.map(_._1)))
  }

  private def update(raw: String, request: Request) = as("santa-update", request) { email =>
    for
      exchange <- id(raw)
      _        <- organizing(email, exchange)
      in       <- body[SaveExchange](request)
      _        <- refuse(Status.BadRequest, "Give it a name.").when(in.name.trim.isEmpty || in.name.length > 100)
      _        <- store.updateExchange(exchange, in.name.trim, in.budget.trim.take(40))
    yield ok(Ok())
  }

  private def members(raw: String, request: Request) = as("santa-members", request) { email =>
    for
      exchange <- id(raw)
      _        <- organizing(email, exchange)
      in       <- body[SaveMembers](request)
      drawn    <- store.drawnPeople(exchange)
      parsed    = Members.parse(in.lines)
      (people, typos) = parsed
      // Someone already drawn can't just vanish (their draw would point at nobody): a new address
      // for them goes through Change someone's email, which carries their draw along.
      dropped   = drawn.toList.filterNot((email, _) => people.exists(_.email == email)).sortBy(_._2._1)
      problems  = typos ++ dropped.map((email, who) => s"${who._1} ($email) is in the ${who._2} draw. To give them a new address, use Change someone's email below.")
      // Nothing is saved while any line has a problem, so a typo never drops someone silently.
      _        <- store.replaceMembers(exchange, people).when(problems.isEmpty)
    yield ok(MembersSaved(people, problems))
  }

  private def changeEmail(raw: String, request: Request) = as("santa-change-email", request) { email =>
    for
      exchange <- id(raw)
      _        <- organizing(email, exchange)
      in       <- body[ChangeEmail](request)
      from      = Members.normalizeEmail(in.from)
      to        = Members.normalizeEmail(in.to)
      _        <- refuse(Status.BadRequest, "That new email address doesn't look right.").unless(Members.parse(s"x, $to, x")._2.isEmpty)
      moved    <- store.changeEmail(exchange, from, to).catchSome { case EmailTaken => ZIO.fail(Refused(error(Status.Conflict, s"$to is already in this exchange."))) }
      _        <- refuse(Status.NotFound, "That person isn't in this exchange.").unless(moved)
      _        <- ZIO.logInfo("A person's email was changed in an exchange") @@ ZIOAspect.annotated("stage" -> "santa-change-email", "app" -> "santa")
    yield ok(Ok())
  }

  private def practice(raw: String, request: Request) = as("santa-practice", request) { email =>
    for
      exchange               <- id(raw)
      found                  <- organizing(email, exchange)
      (name, budget, members) = found
      in                     <- body[Practice](request)
      year                   <- thisYear
      avoid                  <- rules(exchange, year, in.avoidLastYear)
      pairs                  <- ZIO.fromEither(Draw(members, avoid)).mapError(reason => Refused(error(Status.BadRequest, reason)))
      sample                  = pairs.headOption.fold("")(p => Letters.render(in.letter, p.giver.name, p.receiver.name, budget, appUrl))
    yield ok(PracticeResult(pairs.map(p => PracticePair(p.giver.name, p.receiver.name)), sample))
  }

  private def startDraw(raw: String, request: Request) = as("santa-draw", request) { email =>
    for
      exchange               <- id(raw)
      found                  <- organizing(email, exchange)
      (name, budget, members) = found
      in                     <- body[StartDraw](request)
      year                   <- thisYear
      _                      <- refuse(Status.ServiceUnavailable, "Sending email isn't set up on the server, so names can't be drawn yet.").when(sender.isEmpty)
      _                      <- refuse(Status.BadRequest, s"Type the exchange's name, $name, to confirm.").unless(in.confirm.trim == name)
      _                      <- refuse(Status.BadRequest, "Draw this year or next.").unless(in.year == year || in.year == year + 1)
      _                      <- refuse(Status.BadRequest, "Pick a letter.").unless(Letters.byId.contains(in.letter))
      avoid                  <- rules(exchange, in.year, in.avoidLastYear)
      pairs                  <- ZIO.fromEither(Draw(members, avoid)).mapError(reason => Refused(error(Status.BadRequest, reason)))
      _                      <- store.saveDraw(exchange, in.year, in.letter, budget, email, pairs)
      _                      <- ZIO.logInfo(s"Names drawn: ${pairs.size} letters to send") @@ ZIOAspect.annotated("stage" -> "santa-draw", "app" -> "santa")
      _                      <- ZIO.foreachDiscard(sender)(_.poke)
      draws                  <- today.flatMap(store.statuses(exchange, _))
    yield ok(draws)
  }

  /** What a draw for `year` keeps out: the never-pairs, and (unless allowed) last year's pairs. */
  private def rules(exchange: UUID, year: Int, avoidLastYear: Boolean): Task[Set[(String, String)]] =
    for
      never    <- store.neverPairs(exchange)
      previous <- if avoidLastYear then store.previousPairs(exchange, year) else ZIO.none
    yield never.map(p => (p.giver, p.receiver)).toSet ++ previous.fold(Set.empty)(_._2)

  private def saveNeverPairs(raw: String, request: Request) = as("santa-never-pairs", request) { email =>
    for
      exchange               <- id(raw)
      found                  <- organizing(email, exchange)
      (_, _, members)         = found
      in                     <- body[SaveNeverPairs](request)
      listed                  = members.map(_.email).toSet
      pairs                   = in.pairs.map(p => NeverPair(Members.normalizeEmail(p.giver), Members.normalizeEmail(p.receiver)))
      _                      <- refuse(Status.BadRequest, "Pick two people from the list.").unless(pairs.forall(p => listed(p.giver) && listed(p.receiver) && p.giver != p.receiver))
      _                      <- store.replaceNeverPairs(exchange, pairs.distinct)
    yield ok(Ok())
  }

  private def remind(raw: String, request: Request) = as("santa-remind", request) { email =>
    for
      draw      <- id(raw)
      organizer <- store.drawOrganizer(draw)
      _         <- refuse(Status.NotFound, "That isn't one of yours.").unless(organizer.contains(email))
      in        <- body[Remind](request)
      _         <- refuse(Status.BadRequest, "Confirm first.").unless(in.confirm)
      _         <- stillOpen(draw)
      _         <- refuse(Status.ServiceUnavailable, "Sending email isn't set up on the server.").when(mailer.isEmpty)
      due       <- store.dueReminders(draw)
      (reminders, skipped) = due
      _         <- ZIO.foreachDiscard(reminders) { r =>
                     r.kind match
                       case "wishes" =>
                         tell("santa-remind", r.email, "Secret Santa: what would you like?",
                           s"""Hi ${r.name},
                              |
                              |Your Secret Santa doesn't know what you'd like yet. Add a few ideas at $appUrl.
                              |
                              |Santa""".stripMargin)
                       case _ =>
                         tell("santa-remind", r.email, s"Secret Santa: ${r.recipient.getOrElse("your person")}'s list is in",
                           s"""Hi ${r.name},
                              |
                              |${r.recipient.getOrElse("Your person")}'s wish list is in, and your gift isn't marked bought yet.
                              |See their list at $appUrl, and tick "I bought it" once you have.
                              |
                              |Santa""".stripMargin)
                   }
      _         <- ZIO.logInfo(s"Reminders sent: ${reminders.size}, skipped (reminded recently): $skipped") @@ ZIOAspect.annotated("stage" -> "santa-remind", "app" -> "santa")
    yield ok(Reminded(reminders.size, skipped))
  }

  private val page = handler(web.page)

  val routes: Routes[Any, Response] = Routes(
    Method.GET / ""                                         -> page,
    Method.GET / "organize" / string("id")                  -> handler((_: String, _: Request) => web.page),
    Method.GET / "client.js"                                -> handler(web.resource("client.js", MediaType.application.javascript)),
    Method.GET / "app.css"                                  -> handler(web.resource("app.css", MediaType.text.css)),
    Method.GET / "api" / "home"                             -> handler((r: Request) => home(r)),
    Method.PUT / "api" / "draws" / string("id") / "wishes"  -> handler((d: String, r: Request) => saveWishes(d, r)),
    Method.PUT / "api" / "draws" / string("id") / "wishes-for" -> handler((d: String, r: Request) => saveWishesFor(d, r)),
    Method.PUT / "api" / "draws" / string("id") / "bought"  -> handler((d: String, r: Request) => saveBought(d, r)),
    Method.POST / "api" / "draws" / string("id") / "remind" -> handler((d: String, r: Request) => remind(d, r)),
    Method.POST / "api" / "exchanges"                       -> handler((r: Request) => create(r)),
    Method.GET / "api" / "exchanges" / string("id")         -> handler((e: String, r: Request) => organizer(e, r)),
    Method.PUT / "api" / "exchanges" / string("id")         -> handler((e: String, r: Request) => update(e, r)),
    Method.PUT / "api" / "exchanges" / string("id") / "members"  -> handler((e: String, r: Request) => members(e, r)),
    Method.PUT / "api" / "exchanges" / string("id") / "email"       -> handler((e: String, r: Request) => changeEmail(e, r)),
    Method.PUT / "api" / "exchanges" / string("id") / "never-pairs" -> handler((e: String, r: Request) => saveNeverPairs(e, r)),
    Method.POST / "api" / "exchanges" / string("id") / "practice" -> handler((e: String, r: Request) => practice(e, r)),
    Method.POST / "api" / "exchanges" / string("id") / "draws"    -> handler((e: String, r: Request) => startDraw(e, r)),
  ) ++ web.routes
