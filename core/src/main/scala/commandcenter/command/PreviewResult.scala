package commandcenter.command

import commandcenter.event.{KeyModifier, KeyboardShortcut}
import commandcenter.view.Rendered
import commandcenter.CCRuntime.Env
import zio.*

sealed trait PreviewResult[+A] {
  def onRun: RIO[Env, Unit]
  // Actions for running with an exact set of modifiers held (e.g. Shift+Enter). Unlisted sets fall back to `onRun`.
  def alternativeRuns: Map[Set[KeyModifier], RIO[Env, Unit]]
  def runOption: RunOption
  def moreResults: MoreResults
  def score: Double
  def renderFn: () => Rendered
  def shortcuts: Set[KeyboardShortcut]
  // Replaces what another command does when its shortcut is pressed while this preview is selected
  def commandRuns: Map[CommandType, RIO[Env, Unit]]

  def runOption(runOption: RunOption): PreviewResult[A]

  def moreResults(moreResults: MoreResults): PreviewResult[A]

  def score(score: Double): PreviewResult[A]

  def onRun(onRun: RIO[Env, Unit]): PreviewResult[A]

  def onAlternativeRun(modifiers: KeyModifier*)(onRun: RIO[Env, Unit]): PreviewResult[A]

  def onCommand(commandType: CommandType)(onRun: RIO[Env, Unit]): PreviewResult[A]

  def rendered(rendered: => Rendered): PreviewResult[A]

  def renderedAnsi(renderedAnsi: => fansi.Str): PreviewResult[A] = rendered(Rendered.Ansi(renderedAnsi))

  // A catch-all result (e.g. web search for the raw input) that isn't a real match, so "run all" skips it
  def isFallback: Boolean

  def asFallback: PreviewResult[A]

  def onRunSandboxedLogged: URIO[Env, Unit] = runSandboxedLogged(Set.empty)

  def runSandboxedLogged(modifiers: Set[KeyModifier]): URIO[Env, Unit] =
    alternativeRuns.getOrElse(modifiers, onRun).catchAllCause { c =>
      val commandName = this match {
        case _: PreviewResult.None    => ""
        case p: PreviewResult.Some[A] => p.source.getClass.getCanonicalName
      }

      c.squash match {
        case RunError.Ignore => ZIO.unit
        case _               => ZIO.logWarningCause(s"Failed to run $commandName", c)
      }
    }
}

object PreviewResult {

  final case class None(
      onRun: RIO[Env, Unit],
      alternativeRuns: Map[Set[KeyModifier], RIO[Env, Unit]],
      runOption: RunOption,
      moreResults: MoreResults,
      score: Double,
      renderFn: () => Rendered,
      commandRuns: Map[CommandType, RIO[Env, Unit]] = Map.empty
  ) extends PreviewResult[Nothing] {
    def runOption(runOption: RunOption): PreviewResult[Nothing] = copy(runOption = runOption)

    def moreResults(moreResults: MoreResults): PreviewResult[Nothing] = copy(moreResults = moreResults)

    def score(score: Double): PreviewResult[Nothing] = copy(score = score)

    def onRun(onRun: RIO[Env, Unit]): PreviewResult[Nothing] = copy(onRun = onRun)

    def onAlternativeRun(modifiers: KeyModifier*)(onRun: RIO[Env, Unit]): PreviewResult[Nothing] =
      copy(alternativeRuns = alternativeRuns.updated(modifiers.toSet, onRun))

    def onCommand(commandType: CommandType)(onRun: RIO[Env, Unit]): PreviewResult[Nothing] =
      copy(commandRuns = commandRuns.updated(commandType, onRun))

    def rendered(rendered: => Rendered): PreviewResult[Nothing] = copy(renderFn = () => rendered)

    def shortcuts: Set[KeyboardShortcut] = Set.empty

    def isFallback: Boolean = false

    def asFallback: PreviewResult[Nothing] = this
  }

  final case class Some[+A](
      source: Command[A],
      result: A,
      onRun: RIO[Env, Unit],
      alternativeRuns: Map[Set[KeyModifier], RIO[Env, Unit]],
      runOption: RunOption,
      moreResults: MoreResults,
      score: Double,
      renderFn: () => Rendered,
      isFallback: Boolean = false,
      commandRuns: Map[CommandType, RIO[Env, Unit]] = Map.empty
  ) extends PreviewResult[A] {
    def runOption(runOption: RunOption): PreviewResult[A] = copy(runOption = runOption)

    def moreResults(moreResults: MoreResults): PreviewResult[A] = copy(moreResults = moreResults)

    def score(score: Double): PreviewResult[A] = copy(score = score)

    def onRun(onRun: RIO[Env, Unit]): PreviewResult[A] = copy(onRun = onRun)

    def onAlternativeRun(modifiers: KeyModifier*)(onRun: RIO[Env, Unit]): PreviewResult[A] =
      copy(alternativeRuns = alternativeRuns.updated(modifiers.toSet, onRun))

    def onCommand(commandType: CommandType)(onRun: RIO[Env, Unit]): PreviewResult[A] =
      copy(commandRuns = commandRuns.updated(commandType, onRun))

    def rendered(rendered: => Rendered): PreviewResult[A] = copy(renderFn = () => rendered)
    def renderFn(renderFn: A => Rendered): PreviewResult[A] = copy(renderFn = () => renderFn(result))

    def shortcuts: Set[KeyboardShortcut] = source.shortcuts

    def asFallback: PreviewResult[A] = copy(isFallback = true)
  }

  def nothing(rendered: Rendered): PreviewResult[Nothing] =
    PreviewResult.None(ZIO.unit, Map.empty, RunOption.Hide, MoreResults.Exhausted, Scores.default, () => rendered)

  def unit(source: Command[Unit], rendered: Rendered): PreviewResult[Unit] =
    PreviewResult.Some(
      source,
      (),
      ZIO.unit,
      Map.empty,
      RunOption.Hide,
      MoreResults.Exhausted,
      Scores.default,
      () => rendered
    )
}
