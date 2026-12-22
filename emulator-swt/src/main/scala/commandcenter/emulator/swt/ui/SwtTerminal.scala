package commandcenter.emulator.swt.ui

import commandcenter.*
import commandcenter.command.*
import commandcenter.emulator.swt.event.KeyEventExtensions.KeyEventExtension
import commandcenter.emulator.swt.event.KeyboardShortcutUtil
import commandcenter.emulator.util.{AnsiRun, WindowsIme}
import commandcenter.event.KeyModifier
import commandcenter.ui.SearchDebouncer
import commandcenter.util.{Debouncer, OS, WindowManager}
import commandcenter.util.RuntimeExtensions.*
import commandcenter.view.{Rendered, Style}
import commandcenter.CCRuntime.Env
import org.eclipse.swt.custom.StyleRange
import org.eclipse.swt.events.{KeyAdapter, KeyEvent, ModifyEvent, ModifyListener}
import org.eclipse.swt.SWT
import zio.*

import java.awt.Dimension
import scala.collection.mutable
import scala.util.Try

final case class SwtTerminal(
    terminal: RawSwtTerminal,
    searchDebouncer: Debouncer[Env, Nothing, Unit],
    commandCursorRef: Ref[Int],
    searchResultsRef: Ref[SearchResults[Any]],
    consecutiveOpenCountRef: Ref[Int]
)(implicit runtime: Runtime[Env])
    extends BaseGuiTerminal {
  val terminalType: TerminalType = TerminalType.Swt

  protected val tray: SwtTray = new SwtTray(terminal.display, terminal.shell, fork)

  // UI-thread only: line start offsets of the text currently shown in `outputBox`
  private var displayedLineStarts: Vector[Int] = Vector.empty

  terminal.display.asyncExec { () =>
    if (OS.os == OS.Windows) {
      // SWT sends KeyDown for both the key and its character message; both share the original message time
      var suppressedTime: Option[Int] = None

      terminal.inputBox.addListener(
        SWT.KeyDown,
        e =>
          if (suppressedTime.contains(e.time)) e.doit = false
          else {
            // SWT reports letter keys as lowercase characters; Windows virtual-key codes are uppercase
            val virtualKey = if (e.keyCode >= 'a' && e.keyCode <= 'z') e.keyCode - 'a' + 'A' else e.keyCode
            val commandModifier = (e.stateMask & (SWT.CTRL | SWT.ALT | SWT.COMMAND)) != 0
            // Listener runs on SWT's UI thread, which owns the input box, so GetFocus returns its handle
            if (WindowsIme.resendIfBypassed(WindowsIme.focusedWindowHandle, virtualKey, commandModifier)) {
              suppressedTime = Some(e.time)
              e.doit = false
            }
          }
      )
    }

    terminal.inputBox.addModifyListener(new ModifyListener {

      override def modifyText(e: ModifyEvent): Unit = {
        val searchTerm = terminal.inputBox.getText
        runtime.unsafeRun(ZIO.logTrace(s"Input text was modified to `$searchTerm`") *> onInputChanged(searchTerm))
      }
    })

    terminal.outputBox.addKeyListener(new KeyAdapter {
      override def keyPressed(e: KeyEvent): Unit =
        e.keyCode match {
          case SWT.ESC =>
            fork {
              invoke {
                terminal.inputBox.setSelection(terminal.inputBox.getText.length)
                terminal.inputBox.setFocus()
              }
            }

          case _ =>
            val shortcutPressed = KeyboardShortcutUtil.fromKeyEvent(e)

            fork {
              invoke {
                val text = terminal.outputBox.getSelectionText
                terminal.inputBox.setText(text)
                terminal.inputBox.setSelection(text.length)
                terminal.inputBox.setFocus()
              }.whenZIO(Conf.get(_.keyboard.outputLookupShortcut == shortcutPressed))
            }
        }
    })

    terminal.inputBox.addKeyListener(new KeyAdapter {
      // Modifiers held when Enter was pressed, so they still count if released before Enter
      private var enterModifiers: Set[KeyModifier] = Set.empty

      override def keyReleased(e: KeyEvent): Unit =
        e.keyCode match {
          case SWT.CR | SWT.KEYPAD_CR =>
            val modifiers = enterModifiers
            enterModifiers = Set.empty
            fork(onRelease(runSelected(modifiers)))
          case SWT.ESC => fork(onRelease(resetAndHide))
          case _       => ()
        }

      override def keyPressed(e: KeyEvent): Unit =
        e.keyCode match {
          // We also check the `character` field to that hitting `Enter` in IME composition mode doesn't immediately
          // run the command. Ctrl+Enter produces LF instead of CR.
          case SWT.CR if e.character == SWT.CR || (e.character == SWT.LF && (e.stateMask & SWT.CTRL) != 0) =>
            enterModifiers = KeyboardShortcutUtil.fromKeyEvent(e).modifiers
            fork(onPress(runSelected(enterModifiers)))
          case SWT.KEYPAD_CR =>
            enterModifiers = KeyboardShortcutUtil.fromKeyEvent(e).modifiers
            fork(onPress(runSelected(enterModifiers)))
          case SWT.ESC                       => fork(onPress(resetAndHide))
          case SWT.ARROW_DOWN if e.isAltDown => fork(invoke(terminal.outputBox.setFocus()))

          case SWT.ARROW_UP | SWT.ARROW_DOWN if e.isShiftDown =>
            e.doit = false // Must be set synchronously in the SWT callback, so it can't be part of the effect

            fork(recallInput(if (e.keyCode == SWT.ARROW_UP) 1 else -1))

          case SWT.ARROW_DOWN =>
            e.doit = false // Must be set synchronously in the SWT callback, so it can't be part of the effect

            fork(moveCursor(1).flatMap(renderSelectionCursor))

          case SWT.ARROW_UP =>
            e.doit = false // Must be set synchronously in the SWT callback, so it can't be part of the effect

            fork(moveCursor(-1).flatMap(renderSelectionCursor))

          case _ =>
            val shortcutPressed = KeyboardShortcutUtil.fromKeyEvent(e)
            fork(runShortcut(shortcutPressed))
        }
    })
  }

  protected def exit: UIO[Unit] = ZIO.succeed(java.lang.System.exit(0)).forkDaemon.unit

  private def fork(effect: URIO[Env, Any]): Unit = runtime.unsafeFork(effect)

  private def renderSelectionCursor(cursors: (Int, Int)): UIO[Unit] = {
    val (previousCursor, cursor) = cursors

    invoke {
      val lineStarts = displayedLineStarts
      val ranges = Array(previousCursor -> terminal.darkGray, cursor -> terminal.green).collect {
        case (row, color) if lineStarts.isDefinedAt(row) => new StyleRange(lineStarts(row), 1, null, color)
      }

      if (ranges.nonEmpty) terminal.outputBox.replaceStyleRanges(0, 0, ranges.sortBy(_.start))
      lineStarts.lift(cursor).foreach(terminal.outputBox.setSelection)
    }.when(previousCursor != cursor).unit
  }

  override protected def render(searchResults: SearchResults[Any]): URIO[Env, Unit] =
    for {
      commandCursor <- commandCursorRef.get
      snapshot      <- ZIO.succeed(renderSnapshot(searchResults, commandCursor))
      config        <- Conf.config
      _             <- invoke {
             if (snapshot.text.isEmpty || !terminal.shell.isVisible) {
               terminal.outputBox.setVisible(false)
               terminal.outputBoxGridData.exclude = true
               terminal.outputBox.setText("")
               displayedLineStarts = Vector.empty
             } else {
               terminal.outputBox.setVisible(true)
               terminal.outputBoxGridData.exclude = false
               terminal.outputBox.setText(snapshot.text)
               snapshot.customFonts.foreach { f =>
                 f.range.font = terminal.styledFont(f.family, f.size, f.range.fontStyle)
               }
               terminal.outputBox.setStyleRanges(snapshot.styles)
               displayedLineStarts = snapshot.lineStarts
             }

             val maxHeight = config.display.maxHeight

             // Measuring lays out every line, which is slow. Skip it if the lines can't fit even without wrapping
             // (custom fonts can be smaller than the line height).
             val exceedsMaxHeight = snapshot.customFonts.isEmpty && terminal.outputBox.getVisible &&
               terminal.outputBox.getLineCount * terminal.outputBox.getLineHeight >= maxHeight

             val newHeight =
               if (exceedsMaxHeight) maxHeight
               // The scrollbar displays as scrollable even if it's the exact size, so add one more pixel to prevent that.
               else (terminal.shell.computeSize(config.display.width, SWT.DEFAULT).y + 1) min maxHeight

             terminal.shell.setSize(config.display.width, newHeight)

             terminal.outputBox.setSelection(snapshot.scrollToPosition)
           }
    } yield ()

  // Built off the UI thread as an immutable snapshot so the text and its style ranges are always applied together.
  private def renderSnapshot(searchResults: SearchResults[Any], commandCursor: Int): SwtTerminal.RenderSnapshot = {
    val buffer = new StringBuilder
    val lineStarts = Vector.newBuilder[Int]
    val styles = mutable.ArrayBuffer.empty[StyleRange]
    val customFonts = Vector.newBuilder[SwtTerminal.CustomFont]
    var scrollToPosition = 0

    searchResults.rendered.zipWithIndex.foreach { case (rendered, row) =>
      if (row > 0) buffer.append("\n")
      if (row == commandCursor) scrollToPosition = buffer.length

      val barColor = if (row == commandCursor) terminal.green else terminal.darkGray
      lineStarts.addOne(buffer.length)
      styles.append(new StyleRange(buffer.length, 1, terminal.black, barColor))
      buffer.append("  ")

      rendered match {
        case Rendered.Styled(segments) =>
          segments.foreach { styledText =>
            val range = new StyleRange(buffer.length, styledText.text.length, null, null)
            buffer.append(styledText.text)

            var fontFamily = Option.empty[String]
            var fontSize = Option.empty[Int]

            styledText.styles.foreach {
              case Style.Bold                   => range.fontStyle |= SWT.BOLD
              case Style.Italic                 => range.fontStyle |= SWT.ITALIC
              case Style.Underline              => range.underline = true
              case Style.ForegroundColor(color) => range.foreground = terminal.toSwtColor(color)
              case Style.BackgroundColor(color) => range.background = terminal.toSwtColor(color)
              case Style.FontFamily(family)     => fontFamily = Some(family)
              case Style.FontSize(size)         => fontSize = Some(size)
            }

            if (range.length > 0) {
              styles.append(range)
              if (fontFamily.nonEmpty || fontSize.nonEmpty)
                customFonts.addOne(SwtTerminal.CustomFont(range, fontFamily, fontSize))
            }
          }

        case Rendered.Ansi(ansiStr) =>
          AnsiRun.runs(ansiStr).foreach { run =>
            val start = buffer.length
            buffer.append(run.text)

            val foreground = terminal.fromFansiColorCode(run.foreground)
            val background = terminal.fromFansiColorCode(run.background)

            // Don't bother wastefully creating a StyleRange object
            if (foreground.nonEmpty || background.nonEmpty)
              styles.append(new StyleRange(start, run.text.length, foreground.orNull, background.orNull))
          }
      }
    }

    SwtTerminal.RenderSnapshot(
      buffer.toString,
      styles.toArray,
      customFonts.result(),
      lineStarts.result(),
      scrollToPosition
    )
  }

  def invoke(effect: => Unit): UIO[Unit] =
    ZIO.succeed(terminal.display.asyncExec(() => effect))

  // Evaluated on the UI thread. Exceptions are passed to the callback so the fiber can't hang.
  def invokeReturn[A](effect: => A): Task[A] =
    ZIO.async { cb =>
      terminal.display.asyncExec(() => cb(Exit.fromTry(Try(effect))))
    }

  protected def updateInput(f: String => Option[String]): UIO[Unit] =
    invoke {
      f(terminal.inputBox.getText).foreach { text =>
        terminal.inputBox.setText(text)
        terminal.inputBox.setSelection(text.length)
      }
    }

  def reset: URIO[Env, Unit] =
    for {
      _ <- commandCursorRef.set(0)
      _ <- invoke {
             terminal.inputBox.setText("")
           }
      _ <- replaceResults(SearchResults.empty)
    } yield ()

  override def openActivated: RIO[Env, Unit] =
    for {
      consecutiveOpenCount <- consecutiveOpenCountRef.updateAndGet(_ + 1)
      config               <- Conf.config
      _                    <- openAndActivate(config.general.reopenDelay)
      _                    <- ZIO.foreachDiscard(config.display.alternateOpacity) { alternateOpacity =>
             setOpacity(if (consecutiveOpenCount % 2 == 0) alternateOpacity else config.display.opacity).ignore
           }
    } yield ()

  def open: URIO[Env, Unit] =
    for {
      conf <- Conf.config
      _    <- invoke {
             val bounds = terminal.display.getPrimaryMonitor.getClientArea
             val x = (bounds.width - terminal.shell.getSize.x) / 2
             terminal.shell.setLocation(x + conf.display.offsetX, conf.display.offsetY)
             terminal.shell.open()
           }
    } yield ()

  protected def hideWindow: URIO[Conf, Unit] =
    for {
      keepOpen <- Conf.get(_.general.keepOpen)
      _        <- if (keepOpen)
             WindowManager.switchFocusToPreviousActiveWindow.ignore
           else
             invoke(terminal.shell.setVisible(false))
      _ <- consecutiveOpenCountRef.set(0)
    } yield ()

  def activate: UIO[Unit] =
    invoke(terminal.shell.forceActive())

  def opacity: RIO[Env, Float] = invokeReturn(terminal.shell.getAlpha / 255.0f)

  def setOpacity(opacity: Float): RIO[Env, Unit] = invoke(terminal.shell.setAlpha((255 * opacity).toInt))

  def isOpacitySupported: URIO[Env, Boolean] = ZIO.succeed(true)

  def size: RIO[Env, Dimension] =
    invokeReturn {
      val size = terminal.shell.getSize
      new Dimension(size.x, size.y)
    }

  def setSize(width: Int, height: Int): RIO[Env, Unit] = invoke(terminal.shell.setSize(width, height))

  def reload: RIO[Env, Unit] =
    for {
      config <- Conf.reload
      _      <- setOpacity(config.display.opacity)
      _      <- invoke {
             val previousFont = terminal.inputBox.getFont
             val preferredFont = terminal.getPreferredFont(config.display.fonts)
             terminal.inputBox.setFont(preferredFont)
             terminal.outputBox.setFont(preferredFont)
             // SWT fonts are native resources and must be disposed explicitly.
             if (previousFont != preferredFont) previousFont.dispose()
           }
      _ <- updateTray
    } yield ()
}

object SwtTerminal {

  // Fonts must be created on the UI thread, so they're filled in when the snapshot is shown.
  final private case class CustomFont(range: StyleRange, family: Option[String], size: Option[Int])

  final private case class RenderSnapshot(
      text: String,
      styles: Array[StyleRange],
      customFonts: Vector[CustomFont],
      lineStarts: Vector[Int],
      scrollToPosition: Int
  )

  def create(runtime: Runtime[Env], terminal: RawSwtTerminal): RIO[Scope & Env, SwtTerminal] =
    for {
      searchDebouncer         <- SearchDebouncer.make
      commandCursorRef        <- Ref.make(0)
      searchResultsRef        <- Ref.make(SearchResults.empty[Any])
      consecutiveOpenCountRef <- Ref.make(0)
      swtTerminal = SwtTerminal(terminal, searchDebouncer, commandCursorRef, searchResultsRef, consecutiveOpenCountRef)(
                      runtime
                    )
      _ <- swtTerminal.init
    } yield swtTerminal
}
