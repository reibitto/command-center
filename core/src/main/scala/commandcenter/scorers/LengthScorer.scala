package commandcenter.scorers

import commandcenter.util.StringExtensions.*

object LengthScorer {

  def scoreDefault(target: String, input: String): Double =
    if (target.startsWithIgnoreCase(input))
      1.0 - (target.length - input.length) / target.length.toDouble
    else if (target.containsIgnoreCase(input))
      (1.0 - (target.length - input.length) / target.length.toDouble) * 0.5
    else
      0.0

  /** 1.0 for the full name. A partial name ("d" for "dict") still matches,
    * scaled by how much of it was typed, but down by `partialPrefixWeight`, so
    * it ranks below an exact match even one score tier (10x) lower.
    */
  def scorePrefix(target: String, input: String): Double =
    if (target.equalsIgnoreCase(input))
      1.0
    else if (target.startsWithIgnoreCase(input))
      partialPrefixWeight * input.length / target.length
    else
      0.0

  val partialPrefixWeight: Double = 0.1
}
