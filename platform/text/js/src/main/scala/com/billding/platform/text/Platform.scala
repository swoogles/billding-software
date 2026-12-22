package com.billding.platform.text

import scala.scalajs.js

private[text] object Platform:
  /** Canonical decomposition, so accents can be stripped (java.text.Normalizer isn't in Scala.js). */
  def nfd(s: String): String = s.asInstanceOf[js.Dynamic].normalize("NFD").asInstanceOf[String]
