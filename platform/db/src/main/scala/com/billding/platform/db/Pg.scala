package com.billding.platform.db

import com.augustnagro.magnum.DbCodec
import zio.json.*

import java.sql.{PreparedStatement, ResultSet, Types}
import java.time.{Instant, LocalDate, OffsetDateTime, ZoneOffset}
import java.util.UUID

/** Magnum codecs for the Postgres types our tables use beyond the basics. Import what a store
  * needs: `import com.billding.platform.db.Pg.given` brings `Instant`, `LocalDate`, and `text[]`
  * and `uuid[]` as `List[String]` and `List[UUID]`; a JSONB column is one named given per type, so nothing else turns into JSON
  * by accident:
  * {{{
  * private given steps: DbCodec[List[Step]] = Pg.jsonb
  * }}}
  * Keep those givens in scope where the `sql"..."` is written (`import Store.given`: a `*` import
  * leaves givens out). Without one, Magnum derives a codec for `List` from its Mirror, which
  * compiles and then writes nonsense.
  */
object Pg:
  /** A JSONB column, read and written with the value's zio-json codec. */
  def jsonb[A: JsonCodec]: DbCodec[A] = new DbCodec[A]:
    val queryRepr = "?::jsonb"
    val cols      = IArray(Types.OTHER)
    def readSingle(rs: ResultSet, pos: Int): A =
      rs.getString(pos) match
        case null => null.asInstanceOf[A] // Magnum's Option codec sees wasNull and answers None
        case text => text.fromJson[A].fold(e => throw IllegalStateException(s"Bad JSON in column $pos: $e"), identity)
    def writeSingle(a: A, ps: PreparedStatement, pos: Int): Unit = ps.setString(pos, a.toJson)

  /** A `text[]` column. */
  given textArray: DbCodec[List[String]] with
    val queryRepr = "?"
    val cols      = IArray(Types.ARRAY)
    def readSingle(rs: ResultSet, pos: Int): List[String] =
      rs.getArray(pos) match
        case null  => null
        case array => array.getArray.asInstanceOf[Array[AnyRef]].iterator.map(String.valueOf).toList
    def writeSingle(values: List[String], ps: PreparedStatement, pos: Int): Unit =
      ps.setArray(pos, ps.getConnection.createArrayOf("text", values.toArray[AnyRef]))

  /** A `uuid[]` column, or a list of ids for `= ANY (?)`. */
  given uuidArray: DbCodec[List[UUID]] with
    val queryRepr = "?"
    val cols      = IArray(Types.ARRAY)
    def readSingle(rs: ResultSet, pos: Int): List[UUID] =
      rs.getArray(pos) match
        case null  => null
        case array => array.getArray.asInstanceOf[Array[AnyRef]].iterator.map(_.asInstanceOf[UUID]).toList
    def writeSingle(values: List[UUID], ps: PreparedStatement, pos: Int): Unit =
      ps.setArray(pos, ps.getConnection.createArrayOf("uuid", values.toArray[AnyRef]))

  /** A `date` column. */
  given localDate: DbCodec[LocalDate] =
    DbCodec[java.sql.Date].biMap(d => if d == null then null else d.toLocalDate, java.sql.Date.valueOf)

  /** A `timestamptz` column. */
  given instant: DbCodec[Instant] =
    DbCodec[OffsetDateTime].biMap(t => if t == null then null else t.toInstant, _.atOffset(ZoneOffset.UTC))
