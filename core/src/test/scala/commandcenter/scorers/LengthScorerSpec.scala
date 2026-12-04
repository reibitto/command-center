package commandcenter.scorers

import commandcenter.command.Scores
import zio.test.*

object LengthScorerSpec extends ZIOSpecDefault {

  def spec: Spec[Any, Any] =
    suite("LengthScorerSpec")(
      suite("scorePrefix")(
        test("the full name scores 1, ignoring case") {
          assertTrue(LengthScorer.scorePrefix("dict", "dict") == 1.0, LengthScorer.scorePrefix("dict", "DICT") == 1.0)
        },
        test("a partial name still matches") {
          assertTrue(LengthScorer.scorePrefix("timer", "tim") > 0)
        },
        test("typing more of a name scores higher") {
          assertTrue(LengthScorer.scorePrefix("timer", "tim") > LengthScorer.scorePrefix("timer", "ti"))
        },
        test("a partial name at a high score tier ranks below a full name one tier lower") {
          val partial = Scores.veryHigh * LengthScorer.scorePrefix("dict", "d")
          val exact = Scores.high * LengthScorer.scorePrefix("d", "d")

          assertTrue(partial < exact)
        },
        test("text that isn't a prefix of the name doesn't match") {
          assertTrue(LengthScorer.scorePrefix("dict", "ict") == 0.0, LengthScorer.scorePrefix("dict", "dicts") == 0.0)
        }
      )
    )
}
