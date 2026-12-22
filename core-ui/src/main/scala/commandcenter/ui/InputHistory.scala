package commandcenter.ui

/** The inputs of commands that were run, newest first and without duplicates.
  * `draft` is what the user was typing before going back to an older input.
  */
final case class InputHistory(entries: Vector[String], draft: String) {

  def add(input: String): InputHistory =
    if (input.isBlank) this
    else InputHistory((input +: entries.filterNot(_ == input)).take(InputHistory.MaxEntries), "")

  /** Call before `step` so the user can get back to an input that isn't in the
    * history.
    */
  def saveDraft(input: String): InputHistory =
    if (entries.contains(input)) this else copy(draft = input)

  /** The input that's `delta` entries older than `input` (or newer if
    * negative). The draft comes after the newest entry. `None` if there's
    * nothing further in that direction.
    */
  def step(delta: Int, input: String): Option[String] =
    entries.indexOf(input) + delta match {
      case InputHistory.DraftIndex => Some(draft)
      case index                   => entries.lift(index)
    }
}

object InputHistory {
  val MaxEntries: Int = 100

  // Same as what `indexOf` returns for an input that isn't in the history
  private val DraftIndex: Int = -1

  val empty: InputHistory = InputHistory(Vector.empty, "")
}
