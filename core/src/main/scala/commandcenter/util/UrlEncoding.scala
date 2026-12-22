package commandcenter.util

import java.nio.charset.StandardCharsets

/** Percent-encodes text for use inside a URL (RFC 3986). */
object UrlEncoding {
  private val unreserved: Set[Char] = (('a' to 'z') ++ ('A' to 'Z') ++ ('0' to '9') ++ "-._~").toSet

  // `+` is left out since many servers decode it as a space
  private val pathSegmentChars: Set[Char] = unreserved ++ "!$&'()*,;=:@"
  private val queryValueChars: Set[Char] = pathSegmentChars ++ "/?" -- "&="

  def pathSegment(text: String): String = encode(text, pathSegmentChars)

  def queryValue(text: String): String = encode(text, queryValueChars)

  private def encode(text: String, allowed: Set[Char]): String =
    text
      .getBytes(StandardCharsets.UTF_8)
      .map { byte =>
        val char = (byte & 0xff).toChar
        if (allowed.contains(char)) char.toString else f"%%${byte & 0xff}%02X"
      }
      .mkString
}
