package com.billding.platform.db

import com.augustnagro.magnum.*
import com.billding.platform.hosting.Requests.*
import zio.*
import zio.http.*
import zio.json.*

import javax.sql.DataSource

/** One JSON document per signed-in person, for an app whose state is "what each person picked or
  * wrote down" (picks, to-dos, settings, a tracker): no tables or API of its own.
  *
  * {{{
  * pool <- context.database("myapp")
  * docs <- UserDocs.open(pool)
  * yield UserDocs.routes(docs, Prefs(), stage = "myapp")(Prefs.check) ++ ...
  * }}}
  *
  * The table (`user_docs` unless named) lives in the app's schema and is created if missing:
  * `email TEXT PRIMARY KEY, body JSONB, updated_at TIMESTAMPTZ`. The client side is
  * platform/client's `UserDoc`.
  */
final class UserDocs private (ds: DataSource, table: SqlLiteral):
  private val db = Sql(ds, "user-docs")

  def get(email: String): Task[Option[String]] =
    db.connect("get")(sql"SELECT body::text FROM $table WHERE email = $email".query[String].run().headOption)

  def put(email: String, body: String): Task[Unit] =
    db.connect("put") {
      sql"INSERT INTO $table (email, body) VALUES ($email, $body::jsonb) ON CONFLICT (email) DO UPDATE SET body = EXCLUDED.body, updated_at = now()"
        .update.run()
    }.unit

  private def create: Task[Unit] =
    db.connect("create") {
      sql"""CREATE TABLE IF NOT EXISTS $table (
              email      TEXT        PRIMARY KEY,
              body       JSONB       NOT NULL,
              updated_at TIMESTAMPTZ NOT NULL DEFAULT now()
            )""".update.run()
    }.unit

object UserDocs:
  /** The documents in `table` of the pool's schema, creating the table if it isn't there. */
  def open(ds: DataSource, table: String = "user_docs"): Task[UserDocs] =
    require(table.matches("[a-z_][a-z0-9_]*"), s"not a plain table name: $table")
    val docs = UserDocs(ds, SqlLiteral(table))
    docs.create.as(docs)

  /** `GET /api/me`: the person's document, or `empty` before they've saved one. `PUT /api/me`:
    * saves the body after `check`, which tidies it or says what's wrong (a 400 with the first few
    * problems), and answers with what was saved.
    */
  def routes[A: JsonCodec](docs: UserDocs, empty: A, stage: String, maxBytes: Int = 64 * 1024)(
    check: A => Either[List[String], A] = (a: A) => Right(a)
  ): Routes[Any, Response] =
    def mine(request: Request) =
      for
        who    <- me(request)
        stored <- docs.get(who)
        doc    <- stored.fold(ZIO.succeed(empty))(json =>
                    ZIO.fromEither(json.fromJson[A]).mapError(e => IllegalStateException(s"a stored document doesn't read: $e")))
      yield ok(doc)

    def save(request: Request) =
      for
        who   <- me(request)
        in    <- body[A](request, maxBytes)
        clean <- check(in) match
                   case Right(a)       => ZIO.succeed(a)
                   case Left(problems) => refuse(Status.BadRequest, problems.take(3).mkString("; "))
        _     <- docs.put(who, clean.toJson)
      yield ok(clean)

    Routes(
      Method.GET / "api" / "me" -> handler((r: Request) => handle(s"$stage-me")(mine(r))),
      Method.PUT / "api" / "me" -> handler((r: Request) => handle(s"$stage-save")(save(r))),
    )
