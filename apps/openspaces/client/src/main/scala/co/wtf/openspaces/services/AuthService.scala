package co.wtf.openspaces.services


import com.raquo.laminar.api.L.EventStream
import org.scalajs.dom
import org.scalajs.dom.window
import scala.scalajs.js.URIUtils
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future

import co.wtf.openspaces.{Person, RandomActionClient, Ticket}

/** The web client's view of sign-in. Sign-in itself is central (auth.<domain>): the app's
  * session cookie is HttpOnly and travels with every call, so there are no tokens to keep here.
  */
object AuthService:

  def getCookie(
    name: String,
  ): Option[String] = {
    // A sandboxed frame (the MCP Apps schedule view) may not read cookies at all: treat that as none.
    val cookieString = scala.util.Try(dom.document.cookie).getOrElse("")
    val cookies = cookieString.split(";")

    cookies.find(_.trim.startsWith(s"$name=")) match {
      case Some(cookie) =>
        val encodedValue = cookie.trim.substring(name.length + 1)
        Some(URIUtils.decodeURIComponent(encodedValue))
      case None => None
    }
  }

  def deleteCookie(
    name: String,
  ) =
    dom.document.cookie =
      name + "=; expires=Thu, 01 Jan 1970 00:00:00 UTC; path=/;";

  /** This person's OpenSpaces name (a GitHub login, else an email), from the display cookie
    * the server sets for whoever central sign-in verified.
    */
  def getGitHubUsername(): com.raquo.laminar.api.L.Var[Person] =
    val username = getCookie("github_username")
      .map(Person(_))
      .getOrElse(Person(""))
    com.raquo.laminar.api.L.Var(username)

  /** Fetch a ticket */
  def fetchTicketWithRefresh(randomActionClient: RandomActionClient): EventStream[Ticket] = {
    EventStream.fromFuture(fetchTicketAsync(randomActionClient))
  }

  /** Fetch a fresh WebSocket ticket. If that fails because the session ended, reload: the page
    * load goes through central sign-in. At most once a minute, so a server error can't loop.
    */
  def fetchTicketAsync(randomActionClient: RandomActionClient): Future[Ticket] =
    randomActionClient.ticket("").recoverWith { case error =>
      val now  = System.currentTimeMillis()
      val last = scala.util.Try(dom.window.sessionStorage.getItem("ticketReloadAt").toLong).getOrElse(0L)
      if now - last > 60 * 1000 then
        dom.window.sessionStorage.setItem("ticketReloadAt", now.toString)
        window.location.reload()
      Future.failed(error)
    }

  /** Fetch authorization status from the server and update AppState */
  def fetchAuthStatus(randomActionClient: RandomActionClient): Future[Unit] =
    import co.wtf.openspaces.{AppState, PendingUser, ApprovedUser}
    val username = getCookie("github_username").getOrElse("")
    if username.isEmpty then
      Future.successful(())
    else
      randomActionClient.authStatus(username).map { response =>
        AppState.isAuthorized.set(response.approved)
        AppState.isServerAdmin.set(response.isAdmin)
        AppState.slackLinked.set(response.slackLinked)
        // Convert PendingUserInfo to PendingUser
        response.pendingUsers.foreach { users =>
          AppState.pendingUsers.set(users.map(u => PendingUser(u.username, u.displayName, u.requestedAt)))
        }
        // Convert ApprovedUserInfo to ApprovedUser
        response.approvedUsers.foreach { users =>
          AppState.approvedUsers.set(users.map(u => ApprovedUser(u.username, u.displayName, u.centrallyGranted)))
        }
        AppState.authStatusLoaded.set(true)
      }.recover { case e =>
        println(s"Failed to fetch auth status: ${e.getMessage}")
        // On error, default to not authorized
        AppState.authStatusLoaded.set(true)
      }
