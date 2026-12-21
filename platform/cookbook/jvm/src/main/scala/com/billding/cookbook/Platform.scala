package com.billding.cookbook

object Platform:
  /** Canonical decomposition, so accents can be stripped. */
  def nfd(s: String): String = java.text.Normalizer.normalize(s, java.text.Normalizer.Form.NFD)
