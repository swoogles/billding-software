package com.billding.dance

import com.billding.platform.client.{Files, Http, KeptFiles}
import org.scalajs.dom
import zio.json.*

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future

/** The videos on this phone: each downloaded once from the bucket and kept in the app's own
  * storage, so it plays instantly and offline, for months, without downloading again.
  * A video a leader removed or remade is cleared to free the space.
  */
private[dance] object VideoFiles:
  private val kept = KeptFiles("dance-videos", "videos")

  /** Which videos (by id, at which version) this phone has, for the list to show. */
  def saved: Future[Map[String, String]] = kept.versions

  /** Drop what isn't in `keep` (id → version) any more. */
  def tidy(keep: Map[String, String]): Unit = kept.tidy(keep)

  /** The phone's copy, or download it (reporting 0–1 as it comes) and keep it. */
  def get(v: Video, progress: Double => Unit): Future[dom.Blob] =
    kept.load(v.id).recover(_ => None).flatMap {
      case Some((v.version, blob)) => Future.successful(blob)
      case _ =>
        download(v, progress).map { blob =>
          kept.save(v.id, v.version, blob)
            .failed.foreach(e => dom.console.warn(s"dance: couldn't keep video ${v.id}: ${e.getMessage}"))
          blob
        }
    }

  private def download(v: Video, progress: Double => Unit): Future[dom.Blob] =
    dom.fetch(s"/api/videos/${v.id}/file").toFuture.flatMap { r =>
      if r.status == 401 then Future.failed(new Exception("Sign in to watch the videos."))
      else if !r.ok then Future.failed(new Exception(s"Couldn't get the video (${r.status}). Try again in a moment."))
      else Files.download(r, "video/mp4", v.size.toDouble, progress)
    }

/** A leader's upload: the recording goes straight to the bucket (it's too big for the app's own
  * server), then the server makes the video from it.
  */
private[dance] object VideoUploads:
  def send(file: dom.File, piece: String, title: String, progress: Double => Unit): Future[Either[String, Video]] =
    Http.post[UploadTicket]("/api/videos/uploads", UploadRequest(piece, file.size.toLong).toJson).flatMap {
      case Left(e) => Future.successful(Left(e))
      case Right(ticket) =>
        Files.put(ticket.url, file, progress).flatMap {
          case Left(e)  => Future.successful(Left(e))
          case Right(_) => Http.post[Video]("/api/videos", VideoUpload(ticket.id, piece, title).toJson)
        }
    }
