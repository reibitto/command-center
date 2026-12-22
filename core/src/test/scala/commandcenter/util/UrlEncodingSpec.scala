package commandcenter.util

import zio.test.*

object UrlEncodingSpec extends ZIOSpecDefault {

  def spec: Spec[Any, Nothing] =
    suite("UrlEncodingSpec")(
      test("query values keep the characters that separate parameters encoded") {
        assertTrue(UrlEncoding.queryValue("a b&c=d+e/f?g#h%") == "a%20b%26c%3Dd%2Be/f?g%23h%25")
      },
      test("path segments can't introduce another segment or a query") {
        assertTrue(UrlEncoding.pathSegment("a b/c?d+e&f=g") == "a%20b%2Fc%3Fd%2Be&f=g")
      },
      test("non-ASCII text is encoded as UTF-8") {
        assertTrue(UrlEncoding.queryValue("é漢") == "%C3%A9%E6%BC%A2")
      }
    )
}
