package commandcenter

import commandcenter.command.*
import commandcenter.emulator.tray.{Tray, TrayMenu, TrayMenuItem}
import commandcenter.event.{KeyModifier, KeyboardShortcut}
import commandcenter.locale.Language
import commandcenter.tools.Tools
import commandcenter.ui.InputHistory
import commandcenter.util.{Debouncer, OS}
import commandcenter.view.Rendered
import commandcenter.CCRuntime.Env
import fansi.Color
import zio.*

import java.util.concurrent.atomic.AtomicReference

abstract class BaseGuiTerminal extends GuiTerminal {

  def searchDebouncer: Debouncer[Env, Nothing, Unit]
  def commandCursorRef: Ref[Int]
  def searchResultsRef: Ref[SearchResults[Any]]
  protected def tray: Tray

  protected def exit: UIO[Unit]

  // Bumped on every open and hide so a pending delayed reopen can detect it was superseded
  private val windowGeneration: Ref[Long] = Unsafe.unsafe(implicit u => Ref.unsafe.make(0L))

  // Not a `Ref`, so it can be used in the same UI-thread step that reads and replaces the input
  private val inputHistory: AtomicReference[InputHistory] = new AtomicReference(InputHistory.empty)

  private def addToHistory(input: String): UIO[Unit] = ZIO.succeed(inputHistory.updateAndGet(_.add(input))).unit

  /** Replaces the input text if `f` returns one. Both happen in a single
    * UI-thread step, so repeated key presses can't see an outdated text.
    */
  protected def updateInput(f: String => Option[String]): UIO[Unit]

  // Shows an older (positive `delta`) or newer input that was run
  protected def recallInput(delta: Int): UIO[Unit] =
    updateInput(input => inputHistory.updateAndGet(_.saveDraft(input)).step(delta, input))

  def init: RIO[Env, Unit] = Conf.get(_.display.opacity).flatMap(setOpacity) *> updateTray

  final def hide: URIO[Env, Unit] = windowGeneration.update(_ + 1) *> hideWindow

  protected def hideWindow: URIO[Env, Unit]

  def setResults(results: SearchResults[Any]): URIO[Env, Unit] =
    replaceResults(results) *> render(results)

  // Releases the previous results, closing any streams they kept open for "More"
  protected def replaceResults(results: SearchResults[Any]): UIO[Unit] =
    commandCursorRef.set(0) *> searchResultsRef.getAndSet(results).flatMap(_.release)

  protected def render(searchResults: SearchResults[Any]): URIO[Env, Unit]

  protected def resetAndHide: ZIO[Env, Nothing, Unit] = hide *> deactivate.ignore *> reset

  protected def onInputChanged(searchTerm: String): URIO[Env, Unit] =
    for {
      config        <- Conf.config
      searchResults <- searchResultsRef.get
      // This is an optimization but it also helps with certain IMEs where they resend all the changes when
      // exiting out of composition mode (committing the changes).
      sameAsLast = searchResults.searchTerm == searchTerm && searchTerm.nonEmpty
      context = CommandContext(Language.detect(searchTerm), this, 1.0)
      // Uninterruptible once the search is done, so the debouncer can't drop (and leak) completed results
      _ <- searchDebouncer(
             ZIO
               .uninterruptibleMask(restore =>
                 restore(Command.search(config.commands, config.aliases, searchTerm, context)).tap(replaceResults)
               )
               .flatMap(render)
               .unless(sameAsLast)
               .unit
           )
    } yield ()

  // Key actions run either on key press or key release, depending on `hideOnKeyRelease`.
  protected def onPress(effect: URIO[Env, Any]): URIO[Env, Unit] =
    effect.unlessZIO(Conf.get(_.general.hideOnKeyRelease)).unit

  protected def onRelease(effect: URIO[Env, Any]): URIO[Env, Unit] =
    effect.whenZIO(Conf.get(_.general.hideOnKeyRelease)).unit

  def openAndActivate(reopenDelay: Option[Duration]): RIO[Env, Unit] =
    for {
      generation <- windowGeneration.updateAndGet(_ + 1)
      _          <- open *> activate
      _          <- ZIO.foreachDiscard(reopenDelay) { delay =>
             (open *> activate).whenZIO(windowGeneration.get.map(_ == generation)).delay(delay)
           }
    } yield ()

  def openActivated: RIO[Env, Unit] = Conf.get(_.general.reopenDelay).flatMap(openAndActivate)

  protected def updateTray: URIO[Env, Unit] =
    Conf
      .get(_.tray)
      .flatMap(config => if (config.enabled) tray.show(trayMenu(config)) else tray.hide)
      .catchAllCause(ZIO.logWarningCause("Failed to update the system tray", _))

  private def trayMenu(config: TrayConfig): TrayMenu =
    TrayMenu(
      open = TrayMenuItem("Open", openActivated.catchAllCause(ZIO.logWarningCause("Failed to open from the tray", _))),
      custom = config.items.map(item => TrayMenuItem(item.name, runTrayItem(item))),
      exit = TrayMenuItem("Exit", exit)
    )

  private def runTrayItem(item: TrayItemConfig): URIO[Env, Unit] =
    for {
      config <- Conf.config
      context = CommandContext(Language.detect(item.command), this, 1.0)
      previewOpt <- Command.searchTopMatch(config.commands, config.aliases, item.command, context)
      _          <- previewOpt match {
             case Some(preview) => preview.onRunSandboxedLogged *> exit.when(preview.runOption == RunOption.Exit)
             case None          =>
               val message = s"No command matches `${item.command}`"
               ZIO.logWarning(s"Tray item `${item.name}`: $message") *> Tools.notify(message, item.name).ignoreLogged
           }
    } yield ()

  // Moves the cursor by `delta`, clamped to the current results. Returns the previous and new cursor.
  protected def moveCursor(delta: Int): UIO[(Int, Int)] =
    searchResultsRef.get.flatMap { results =>
      commandCursorRef.modify { cursor =>
        val next = ((cursor + delta) min (results.previews.length - 1)) max 0
        ((cursor, next), next)
      }
    }

  protected def runShortcut(shortcutPressed: KeyboardShortcut): URIO[Env, Unit] =
    for {
      results <- searchResultsRef.get
      cursor  <- commandCursorRef.get
      selected = results.previews.lift(cursor)
      matches = results.previews.filter(_.shortcuts.contains(shortcutPressed))
      // The selected preview wins over a higher-scored one when both respond to the shortcut
      _ <- selected.filter(matches.contains).orElse(matches.maxByOption(_.score)) match {
             case Some(preview) => addToHistory(results.searchTerm) *> runPreview(preview, selected)
             case None          => runGlobalShortcut(shortcutPressed, selected)
           }
    } yield ()

  // Falls back to a command's own configured `shortcuts` even when the input textbox is empty.
  private def runGlobalShortcut(
      shortcutPressed: KeyboardShortcut,
      selected: Option[PreviewResult[Any]]
  ): URIO[Env, Unit] =
    if (shortcutPressed.isEmpty)
      ZIO.unit
    else
      for {
        config <- Conf.config
        commandOpt = config.commands.find(_.shortcuts.contains(shortcutPressed))
        cmdContext = CommandContext(Language.default, this, 1.0)
        previewOpt <- ZIO.foreach(commandOpt)(Command.searchByCommandName(_, cmdContext)).map(_.flatten)
        _          <- ZIO.foreachDiscard(previewOpt)(runPreview(_, selected))
      } yield ()

  private def runPreview(preview: PreviewResult[Any], selected: Option[PreviewResult[Any]]): URIO[Env, Unit] = {
    val close = preview.runOption != RunOption.RemainOpen

    val commandRun = preview match {
      case p: PreviewResult.Some[Any] => selected.flatMap(_.commandRuns.get(p.source.commandType))
      case _                          => None
    }

    val run = commandRun.fold(preview.onRunSandboxedLogged)(
      _.catchAllCause(c => ZIO.logWarningCause("Failed to run selected preview's command action", c))
    )

    hide.when(close) *> run.forkDaemon *> reset.when(close).unit
  }

  protected def runIndex(
      results: SearchResults[Any],
      cursorIndex: Int,
      modifiers: Set[KeyModifier]
  ): RIO[Env, Option[PreviewResult[Any]]] =
    results.previews.lift(cursorIndex) match {
      case None =>
        (hide *> deactivate.ignore).as(None)

      case previewOpt @ Some(preview) =>
        for {
          _ <- addToHistory(results.searchTerm)
          _ <- (hide *> deactivate.ignore).when(preview.runOption != RunOption.RemainOpen)
          _ <- preview.moreResults match {
                 case more: MoreResults.Remaining[Any] @unchecked if more.totalRemaining.forall(_ > 0) =>
                   for {
                     _                    <- preview.runSandboxedLogged(modifiers).forkDaemon
                     (morePreviews, rest) <- more.nextPage.mapError(_.toThrowable)
                     // The entry becomes the "More" row, with the count updated
                     nextSource =
                       rest.map(r => preview.rendered(Rendered.Ansi(Color.Yellow(r.moreMessage))).moreResults(r))
                     _ <- spliceMore(Some(results), cursorIndex, morePreviews, nextSource)
                   } yield ()

                 case _ =>
                   preview.runSandboxedLogged(modifiers).forkDaemon *> reset.when(
                     preview.runOption != RunOption.RemainOpen
                   )
               }
        } yield previewOpt
    }

  protected def runSelected(modifiers: Set[KeyModifier]): ZIO[Env, Nothing, Unit] =
    for {
      _               <- searchDebouncer.triggerNowAwait
      previousResults <- searchResultsRef.get
      cursorIndex     <- commandCursorRef.get
      resultOpt       <- runIndex(previousResults, cursorIndex, modifiers).orElseSucceed(None)
      _               <- exit.when(resultOpt.map(_.runOption).contains(RunOption.Exit))
    } yield ()

  def deactivate: RIO[Tools, Unit] =
    ZIO
      .whenCaseDiscard(OS.os) { case OS.MacOS =>
        Tools.hide
      }

  // `nextSource` is the "more" entry to show after the new results, if any remain
  def showMore[A](moreResults: Chunk[PreviewResult[A]], nextSource: Option[PreviewResult[A]]): RIO[Env, Unit] =
    commandCursorRef.get.flatMap(spliceMore(None, _, moreResults, nextSource))

  // Replaces the preview at `index` with the new page. Dropped if the results are no longer `expected`
  // (e.g. a new search landed while the page was being fetched).
  private def spliceMore[A](
      expected: Option[SearchResults[Any]],
      index: Int,
      moreResults: Chunk[PreviewResult[A]],
      nextSource: Option[PreviewResult[A]]
  ): URIO[Env, Unit] =
    searchResultsRef.modify { results =>
      if (expected.exists(_ ne results)) (None, results)
      else {
        val (front, back) = results.previews.splitAt(index)

        val previews =
          if (moreResults.isEmpty)
            front ++ Chunk(PreviewResult.nothing(Rendered.Ansi(Color.Yellow("No results found.")))) ++ back.drop(1)
          else
            front ++ moreResults ++ Chunk.fromIterable(nextSource) ++ back.drop(1)

        val updated = results.copy(previews = previews)
        (Some(updated), updated)
      }
    }.flatMap(ZIO.foreachDiscard(_)(render))

}
