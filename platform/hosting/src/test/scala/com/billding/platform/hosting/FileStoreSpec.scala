package com.billding.platform.hosting

import zio.*
import zio.test.*

import java.nio.file.{Files, Path}

object FileStoreSpec extends ZIOSpecDefault:
  private val folder = ZIO.acquireRelease(ZIO.attemptBlocking(Files.createTempDirectory("files-spec")))(d =>
    ZIO.attemptBlocking(Files.walk(d).sorted(java.util.Comparator.reverseOrder()).forEach(Files.delete(_))).orDie)

  def spec = suite("Files an app keeps")(
    test("moving copies what's missing once, reads from either side, and deletes from both") {
      for
        a      <- folder.map(FileStore.folder)
        b      <- folder.map(FileStore.folder)
        both    = FileStore.moving(now = b, old = a)
        _      <- a.put("photos/1", Array[Byte](1), "image/png") *> a.put("photos/2", Array[Byte](2), "image/png")
        before <- both.get("photos/1")
        files   = List("photos/1" -> "image/png", "photos/2" -> "image/png", "photos/lost" -> "image/png")
        first  <- FileStore.copyMissing(files, a, b)
        again  <- FileStore.copyMissing(files, a, b)
        kept   <- a.has("photos/1")
        moved  <- b.get("photos/1")
        _      <- both.put("photos/3", Array[Byte](3), "image/png")
        onlyB  <- a.has("photos/3")
        _      <- both.delete("photos/1") *> both.delete("photos/1")
        gone   <- a.has("photos/1").zip(b.has("photos/1"))
      yield assertTrue(before.map(_.toList).contains(List[Byte](1)), first == 2, again == 0, kept, moved.map(_.toList).contains(List[Byte](1)), !onlyB, gone == (false, false))
    },
  )
