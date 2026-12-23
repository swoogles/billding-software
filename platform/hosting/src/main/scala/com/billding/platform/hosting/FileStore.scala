package com.billding.platform.hosting

import zio.*

import java.nio.file.{Files, Path}

/** Small files an app keeps, such as photos, each under a key like "photos/<id>": in the bucket
  * where there is one, else in a folder.
  */
trait FileStore:
  def put(key: String, bytes: Array[Byte], contentType: String): Task[Unit]
  def get(key: String): Task[Option[Array[Byte]]]
  /** Fine if it's already gone. */
  def delete(key: String): Task[Unit]
  def has(key: String): Task[Boolean]

object FileStore:
  def bucket(store: ObjectStore): FileStore = new FileStore:
    def put(key: String, bytes: Array[Byte], contentType: String) = store.put(store.key(key), bytes, contentType)
    def get(key: String)    = store.read(store.key(key))
    def delete(key: String) = store.delete(store.key(key))
    def has(key: String)    = store.size(store.key(key)).map(_.nonEmpty)

  /** Keys are made by the app, never by whoever asks. */
  def folder(dir: Path): FileStore = new FileStore:
    private def at(key: String) = dir.resolve(key)
    def put(key: String, bytes: Array[Byte], contentType: String) = ZIO.attemptBlocking {
      Files.createDirectories(at(key).getParent)
      Files.write(at(key), bytes): Unit
    }
    def get(key: String)    = ZIO.attemptBlocking(Option.when(Files.exists(at(key)))(Files.readAllBytes(at(key))))
    def delete(key: String) = ZIO.attemptBlocking(Files.deleteIfExists(at(key))).unit
    def has(key: String)    = ZIO.attemptBlocking(Files.exists(at(key)))

  /** Files that are moving from `old` to `now`: read from either, so nothing is missing meanwhile. */
  def moving(now: FileStore, old: FileStore): FileStore = new FileStore:
    def put(key: String, bytes: Array[Byte], contentType: String) = now.put(key, bytes, contentType)
    def get(key: String)    = now.get(key).flatMap(_.fold(old.get(key))(b => ZIO.some(b)))
    def delete(key: String) = now.delete(key) *> old.delete(key)
    def has(key: String)    = now.has(key).flatMap(if _ then ZIO.succeed(true) else old.has(key))

  /** Copies what `now` doesn't have yet, leaving `old` as it was. How many were copied. */
  def copyMissing(files: List[(String, String)], old: FileStore, now: FileStore): Task[Int] =
    ZIO.foreach(files) { (key, contentType) =>
      now.has(key).flatMap {
        case true  => ZIO.succeed(0)
        case false => old.get(key).flatMap(_.fold(ZIO.succeed(0))(bytes => now.put(key, bytes, contentType).as(1)))
      }
    }.map(_.sum)
