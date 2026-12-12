package com.billding.platform.testkit

import com.billding.platform.hosting.SignedInUser
import zio.*
import zio.http.*

/** An app's routes called as the host would, from a test. */
object Calls:
  /** `method path` with `body`, signed in `as` someone (or no one), as the gate would forward it;
    * the reply's status and body.
    */
  def call(
    routes: Routes[Any, Response],
    method: Method,
    path: String,
    as: Option[String] = None,
    body: String = "",
    granted: Boolean = false,
    admin: Boolean = false,
  ): Task[(Status, String)] =
    val base    = Request(method = method, url = URL.decode(path).toOption.get, body = Body.fromString(body))
    val request = as.fold(base)(SignedInUser.claim(base, _, None, granted, admin))
    ZIO.scoped(routes.runZIO(request).flatMap(r => r.body.asString.map(r.status -> _)))
