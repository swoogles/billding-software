package co.wtf.openspaces.db

import com.augustnagro.magnum.*
import com.billding.platform.db.Sql
import zio.*

import javax.sql.DataSource

/** The event in the database, which the Blood version changes too (see V28__changes.sql). */
trait Board:
  /** Runs `work` with nobody else changing the event, in this server or the other version's. */
  def exclusively[A](work: Task[A]): Task[A]

  /** How many times each part has changed, whoever changed it. */
  def versions: Task[Map[Board.Part, Long]]

object Board:
  enum Part(val name: String):
    case Discussions       extends Part("discussions")
    case LightningTalks    extends Part("lightning_talks")
    case HackathonProjects extends Part("hackathon_projects")
    case Activities        extends Part("activities")

  /** For tests without a database: nobody else is there. */
  val alone: Board = new Board:
    def exclusively[A](work: Task[A]): Task[A] = work
    def versions: Task[Map[Part, Long]]        = ZIO.succeed(Map.empty)

  val layer: URLayer[DataSource, Board] = ZLayer.fromZIO(
    for
      ds   <- ZIO.service[DataSource]
      turn <- Semaphore.make(1)
    yield BoardLive(ds, turn)
  )

/** @param turn one at a time from here, so that waiting never holds more than one of the pool's few connections */
private final class BoardLive(ds: DataSource, turn: Semaphore) extends Board:
  private val db = Sql(ds, "openspaces")

  /** The lock is on a connection of its own, as `work` uses others, and goes when its transaction ends. */
  def exclusively[A](work: Task[A]): Task[A] =
    turn.withPermit(ZIO.scoped(locked *> work))

  private val locked: ZIO[Scope, Throwable, Unit] =
    ZIO.acquireRelease(ZIO.attemptBlocking(ds.getConnection))(c =>
      ZIO.attemptBlocking {
        try { c.rollback(); c.setAutoCommit(true) }
        finally c.close()
      }.catchAllCause(cause => ZIO.logErrorCause("Letting go of the event's lock failed", cause) @@ ZIOAspect.annotated("stage", "openspaces-unlock"))
    ).flatMap(c =>
      ZIO.attemptBlocking {
        c.setAutoCommit(false)
        val s = c.createStatement()
        try
          s.execute("SET LOCAL lock_timeout = '5s'")
          s.execute("SELECT pg_advisory_xact_lock(hashtext('openspaces board'))")
        finally s.close()
      }.tapErrorCause(cause => ZIO.logErrorCause("Couldn't get the event's lock", cause) @@ ZIOAspect.annotated("stage", "openspaces-lock"))
    ).unit

  def versions: Task[Map[Board.Part, Long]] =
    db.connect("versions")(sql"SELECT part, version FROM changes".query[(String, Long)].run())
      .map(rows => rows.flatMap((name, version) => Board.Part.values.find(_.name == name).map(_ -> version)).toMap)

/** A part of the event kept in memory, loaded again when something other than `act` has changed it.
  *
  * @param seen     the version `state` is from
  * @param outside  whether something else changed it since [[catchUp]] last said so
  */
final class SharedState[S] private (part: Board.Part, board: Board, state: Ref[S], load: Task[S], seen: Ref[Long], outside: Ref[Boolean], lock: Semaphore):
  /** Runs an action that checks `state` and then writes: alone, and with `state` as the tables are. */
  def act[A](work: Task[A]): Task[A] =
    lock.withPermit(board.exclusively(
      for
        now    <- version
        _      <- refresh(now)
        result <- work
        // Not if it failed: whatever it did write is then loaded next time.
        after  <- version
        _      <- seen.set(after)
      yield result
    ))

  /** What it is now, if something else has changed it since this last said. */
  def catchUp(versions: Map[Board.Part, Long]): Task[Option[S]] =
    lock.withPermit(refresh(versions.getOrElse(part, 0L)) *> outside.getAndSet(false).flatMap(changed => ZIO.when(changed)(state.get)))

  def reload: Task[S] =
    lock.withPermit(version.flatMap(loadAt) *> state.get)

  private val version: Task[Long] = board.versions.map(_.getOrElse(part, 0L))

  // An older answer than what's been seen, asked for before an action here, would only load the same again.
  private def refresh(now: Long): Task[Unit] = seen.get.flatMap(was => ZIO.when(now > was)(loadAt(now)).unit)

  /** `now` was read before loading, so a change during it is loaded again. */
  private def loadAt(now: Long): Task[Unit] =
    for
      loaded <- load
      was    <- state.getAndSet(loaded)
      _      <- seen.set(now)
      _      <- outside.set(true).when(was != loaded)
    yield ()

object SharedState:
  /** Loads it for the first time. */
  def make[S](part: Board.Part, board: Board, load: Task[S]): Task[(Ref[S], SharedState[S])] =
    for
      version <- board.versions.map(_.getOrElse(part, 0L))
      loaded  <- load
      state   <- Ref.make(loaded)
      shared  <- of(part, board, state, load, version)
    yield (state, shared)

  def of[S](part: Board.Part, board: Board, state: Ref[S], load: Task[S], version: Long = 0): UIO[SharedState[S]] =
    for
      seen    <- Ref.make(version)
      outside <- Ref.make(false)
      lock    <- Semaphore.make(1)
    yield SharedState(part, board, state, load, seen, outside, lock)
