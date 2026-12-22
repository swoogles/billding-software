package com.billding.platform.text

private[text] object Platform:
  /** Canonical decomposition, so accents can be stripped. */
  def nfd(s: String): String = java.text.Normalizer.normalize(s, java.text.Normalizer.Form.NFD)
