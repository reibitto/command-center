package commandcenter.ui

import zio.test.*

object InputHistorySpec extends ZIOSpecDefault {

  private def historyOf(inputs: String*): InputHistory = inputs.foldLeft(InputHistory.empty)(_.add(_))

  // Presses the keys one after another, starting with `input` in the input box
  private def press(history: InputHistory, input: String)(deltas: Int*): String =
    deltas
      .foldLeft((history, input)) { case ((history, input), delta) =>
        val saved = history.saveDraft(input)
        (saved, saved.step(delta, input).getOrElse(input))
      }
      ._2

  def spec: Spec[Any, Nothing] =
    suite("InputHistorySpec")(
      test("goes back to older inputs and stops at the oldest") {
        val history = historyOf("a", "b", "c")

        assertTrue(
          press(history, "")(1) == "c",
          press(history, "")(1, 1) == "b",
          press(history, "")(1, 1, 1, 1, 1) == "a",
          press(history, "")(1, 1, 1, 1, 1, -1) == "b"
        )
      },
      test("returns to what was being typed after the newest input") {
        val history = historyOf("a", "b")

        assertTrue(
          press(history, "draft")(1, 1, -1) == "b",
          press(history, "draft")(1, 1, -1, -1) == "draft",
          press(history, "draft")(1, 1, -1, -1, -1) == "draft"
        )
      },
      test("continues from the input of the last command if it's still shown") {
        assertTrue(press(historyOf("a", "b"), "b")(1) == "a", press(historyOf("a", "b"), "b")(-1) == "")
      },
      test("an edited input becomes the new draft") {
        val history = historyOf("a", "b").saveDraft("old draft")

        assertTrue(press(history, "a edited")(1) == "b", press(history, "a edited")(1, -1) == "a edited")
      },
      test("moves repeated inputs to the front and ignores blank ones") {
        assertTrue(historyOf("a", "b", "a", "", "  ").entries == Vector("a", "b"))
      },
      test("only keeps the newest inputs") {
        val history = historyOf((1 to InputHistory.MaxEntries + 1).map(_.toString)*)

        assertTrue(history.entries.size == InputHistory.MaxEntries, history.entries.last == "2")
      },
      test("does nothing without any history") {
        assertTrue(press(InputHistory.empty, "draft")(1) == "draft", press(InputHistory.empty, "draft")(-1) == "draft")
      }
    )
}
