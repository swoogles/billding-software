package com.billding.platform.hosting

/** One spelling per mailbox, so the same person is the same person everywhere: signing in, grants,
  * and every app's own records.
  *
  * Gmail ignores dots in the part before the @, and googlemail.com is gmail.com, so
  * hali.frasure@gmail.com and halifrasure@gmail.com are one inbox and must be one person. A `+tag`
  * is left alone: people use those on purpose, as separate addresses.
  *
  * Every place an email comes in (a sign-in, an admin typing one, an app's members list) goes
  * through `canonical`. Each schema's `canonical_email` SQL function does the same in the
  * database, for rows stored before this, and must agree with it.
  */
object Emails:
  private val GmailDomains = Set("gmail.com", "googlemail.com")

  def canonical(email: String): String =
    val lower = email.trim.toLowerCase
    lower.lastIndexOf('@') match
      case at if at > 0 && GmailDomains.contains(lower.substring(at + 1)) =>
        lower.substring(0, at).replace(".", "") + "@gmail.com"
      case _ => lower
