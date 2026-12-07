package com.billding.platform.hosting

import zio.http.*

/** Who is making a request to a members-only app, as the gate verified it.
  *
  * The host removes this header from every incoming request before routing, so only the gate
  * can set it: an app can trust it.
  */
object SignedInUser:
  val HeaderName = "X-Billding-Email"

  def email(request: Request): Option[String] = request.headers.get(HeaderName)
