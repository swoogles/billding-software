package com.billding.platform.hosting

/** Where the host listens and which domain its apps hang off.
  *
  * Locally the base domain is `localhost`: browsers and curl resolve every `*.localhost` name to
  * this machine, so `http://openspaces.localhost:8080` reaches the OpenSpaces app with no DNS or
  * /etc/hosts setup. In production it is the real domain, served over HTTPS on the default port.
  */
final case class HostConfig(port: Int, baseDomain: String):
  val isLocal: Boolean = baseDomain == "localhost" || baseDomain.endsWith(".localhost")

  def publicUrl(subdomain: String): String =
    if isLocal then s"http://$subdomain.$baseDomain:$port"
    else s"https://$subdomain.$baseDomain"

object HostConfig:
  /** Reads PORT (required) and BASE_DOMAIN (defaults to "localhost"). Fails with the variable's
    * name and what is wrong with it.
    */
  def fromEnv(env: Map[String, String]): Either[String, HostConfig] =
    for
      rawPort <- env.get("PORT").toRight("PORT is not set")
      port    <- rawPort.trim.toIntOption.filter(p => p > 0 && p < 65536)
                   .toRight(s"PORT is not a valid port number (length ${rawPort.length})")
      baseDomain = env.get("BASE_DOMAIN").map(_.trim.toLowerCase.stripPrefix(".")).filter(_.nonEmpty)
                     .getOrElse("localhost")
    yield HostConfig(port, baseDomain)
