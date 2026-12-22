package com.billding.platform.mail

import com.billding.platform.text.*
import jakarta.mail.{Authenticator, Message, PasswordAuthentication, Session, Transport}
import jakarta.mail.internet.{InternetAddress, MimeMessage}
import zio.*

/** Sends email for any app: the auth server's sign-in links, Secret Santa's assignments. */
trait Mailer:
  def send(to: String, subject: String, text: String): Task[Unit]

  /** As `send`, shown as from `fromName` (e.g. "Santa") rather than the account's usual name. */
  def sendAs(fromName: String, to: String, subject: String, text: String): Task[Unit] = send(to, subject, text)

/** An SMTP account to send from. The defaults are Gmail's: a Gmail or Google Workspace address
  * with an app password (https://myaccount.google.com/apppasswords).
  */
final case class SmtpSettings(
  host: String,
  port: Int,
  user: String,
  password: String,
  /** The From address: the account itself, or an alias it may send as. */
  from: String,
  fromName: String,
):
  override def toString = s"SmtpSettings($host:$port, user=$user, from=$from, <password ${password.length} chars>)"

object SmtpSettings:
  /** AUTH_SMTP_USER and AUTH_SMTP_PASSWORD, when both are set; optional with them AUTH_SMTP_HOST
    * (smtp.gmail.com), AUTH_SMTP_PORT (465), AUTH_EMAIL_FROM (the user, or an alias it may send
    * as) and AUTH_EMAIL_FROM_NAME. One account for the whole host. Problems name the variable,
    * never its value.
    */
  def fromEnv(env: Map[String, String]): Either[String, Option[SmtpSettings]] =
    def value(name: String) = env.get(name).flatMap(_.nonBlank)
    (value("AUTH_SMTP_USER"), value("AUTH_SMTP_PASSWORD")) match
      case (None, None)    => Right(None)
      case (Some(_), None) => Left("AUTH_SMTP_USER is set but AUTH_SMTP_PASSWORD is not")
      case (None, Some(_)) => Left("AUTH_SMTP_PASSWORD is set but AUTH_SMTP_USER is not")
      case (Some(user), Some(password)) =>
        value("AUTH_SMTP_PORT").fold(Right(465))(raw => raw.toIntOption.filter(p => p > 0 && p < 65536).toRight(
          s"AUTH_SMTP_PORT must be a port number (got ${raw.length} chars)"
        )).map(port =>
          Some(SmtpSettings(
            host = value("AUTH_SMTP_HOST").getOrElse("smtp.gmail.com"),
            port = port,
            user = user,
            // Google shows app passwords in groups of four ("abcd efgh ..."); the spaces aren't part of it.
            password = password.replace(" ", ""),
            from = value("AUTH_EMAIL_FROM").getOrElse(user),
            fromName = value("AUTH_EMAIL_FROM_NAME").getOrElse("Billding Software"),
          ))
        )

object Mailer:
  final class Smtp(settings: SmtpSettings) extends Mailer:
    private val session: Session =
      val properties = java.util.Properties()
      properties.put("mail.smtp.host", settings.host)
      properties.put("mail.smtp.port", settings.port.toString)
      properties.put("mail.smtp.auth", "true")
      // 465 is TLS from the start; anything else (587) upgrades with STARTTLS, which is required.
      if settings.port == 465 then properties.put("mail.smtp.ssl.enable", "true")
      else
        properties.put("mail.smtp.starttls.enable", "true")
        properties.put("mail.smtp.starttls.required", "true")
      properties.put("mail.smtp.connectiontimeout", "10000")
      properties.put("mail.smtp.timeout", "10000")
      properties.put("mail.smtp.writetimeout", "10000")
      Session.getInstance(
        properties,
        new Authenticator:
          override protected def getPasswordAuthentication = PasswordAuthentication(settings.user, settings.password),
      )

    def send(to: String, subject: String, text: String): Task[Unit] = sendAs(settings.fromName, to, subject, text)

    override def sendAs(fromName: String, to: String, subject: String, text: String): Task[Unit] =
      ZIO.attemptBlocking {
        val message = MimeMessage(session)
        message.setFrom(InternetAddress(settings.from, fromName))
        message.addRecipient(Message.RecipientType.TO, InternetAddress(to, true))
        message.setSubject(subject, "UTF-8")
        message.setText(text, "UTF-8")
        Transport.send(message)
      }.tapError(e =>
        // The exception names the SMTP stage and server reply (e.g. 535 bad credentials), never the password.
        ZIO.logWarning(s"Sending email failed: ${e.getClass.getSimpleName}: ${e.getMessage}")
          @@ ZIOAspect.annotated("stage", "smtp-send") @@ ZIOAspect.annotated("smtpHost", settings.host)
      )

  /** Local development without SMTP: the email goes to the log, link and all. Never used unless
    * dev login is on, which is only ever allowed on localhost.
    */
  object Log extends Mailer:
    def send(to: String, subject: String, text: String): Task[Unit] =
      ZIO.logInfo(s"Email to $to (not sent, local development): $subject\n$text") @@ ZIOAspect.annotated("stage", "dev-mail")

  /** Tests: keeps every email. */
  final class Recording(val sent: Ref[List[(String, String, String)]]) extends Mailer:
    def send(to: String, subject: String, text: String): Task[Unit] = sent.update(_ :+ (to, subject, text))

  def recording: UIO[Recording] = Ref.make(List.empty[(String, String, String)]).map(Recording(_))
