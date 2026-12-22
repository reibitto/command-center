package commandcenter.ui

import com.googlecode.lanterna.{TerminalPosition, TerminalSize, TerminalTextUtils}
import com.googlecode.lanterna.graphics.TextGraphics
import com.googlecode.lanterna.input.{KeyStroke, KeyType}
import com.googlecode.lanterna.screen.Screen.RefreshType
import com.googlecode.lanterna.screen.TerminalScreen
import com.googlecode.lanterna.terminal.{DefaultTerminalFactory, Terminal}
import commandcenter.{CCTerminal, CommandContext, Conf, TerminalType}
import commandcenter.command.*
import commandcenter.locale.Language
import commandcenter.util.{Debouncer, TextUtils}
import commandcenter.view.Rendered
import commandcenter.CCRuntime.Env
import fansi.{Bold, Color, Str}
import zio.*

import java.awt.Dimension

final case class CliTerminal[T <: Terminal](
    terminal: T,
    screen: TerminalScreen,
    graphics: TextGraphics,
    commandCursorRef: Ref[Int],
    textCursorRef: Ref[TextCursor],
    searchResultsRef: Ref[SearchResults[Any]],
    keyHandlersRef: Ref[Map[KeyStroke, URIO[Env, EventResult]]],
    inputHistoryRef: Ref[InputHistory],
    searchDebouncer: Debouncer[Env, Nothing, Unit],
    renderQueue: Queue[SearchResults[Any]],
    buffer: StringBuilder
) extends CCTerminal {

  val prompt: String = "> "
  val terminalType: TerminalType = TerminalType.Cli

  def opacity: RIO[Env, Float] = ZIO.succeed(1.0f)

  def setOpacity(opacity: Float): RIO[Env, Unit] = ZIO.unit

  def isOpacitySupported: URIO[Env, Boolean] = ZIO.succeed(false)

  def size: RIO[Env, Dimension] =
    ZIO.succeed(new Dimension(screen.getTerminalSize.getColumns, screen.getTerminalSize.getRows))

  def setSize(width: Int, height: Int): RIO[Env, Unit] = ZIO.unit

  def reload: RIO[Env, Unit] = Conf.reload.unit

  def defaultKeyHandlers: Map[KeyStroke, URIO[Env, EventResult]] =
    Map(
      new KeyStroke(KeyType.Enter) -> (for {
        _                  <- searchDebouncer.triggerNowAwait
        previousResults    <- searchResultsRef.get
        cursorIndex        <- commandCursorRef.get
        maybePreviewResult <- runSelected(previousResults, cursorIndex)
      } yield maybePreviewResult.map(_.runOption) match {
        case Some(RunOption.Exit)       => EventResult.Exit
        case Some(RunOption.RemainOpen) => EventResult.RemainOpen
        case _                          => EventResult.Success
      }).catchAll(t => ZIO.succeed(EventResult.UnexpectedError(t))),
      new KeyStroke(KeyType.Backspace) -> atTextCursor { column =>
        ZIO.when(buffer.nonEmpty && column > 0) {
          val delta = widthAt(column - 1)
          textCursorRef.update(_.offsetColumnBy(-1, -delta)) *> ZIO.succeed(buffer.deleteCharAt(column - 1))
        }
      },
      new KeyStroke(KeyType.Escape) -> ZIO.succeed(EventResult.Exit),
      new KeyStroke(KeyType.Delete) -> atTextCursor { column =>
        ZIO.when(buffer.nonEmpty && column < buffer.length)(ZIO.succeed(buffer.deleteCharAt(column)))
      },
      new KeyStroke(KeyType.ArrowDown) -> moveCommandCursor(1),
      new KeyStroke(KeyType.ArrowUp) -> moveCommandCursor(-1),
      new KeyStroke(KeyType.ArrowUp, false, false, true) -> recallInput(1),
      new KeyStroke(KeyType.ArrowDown, false, false, true) -> recallInput(-1),
      new KeyStroke(KeyType.ArrowLeft) -> atTextCursor { column =>
        ZIO.when(column > 0)(textCursorRef.update(_.offsetColumnBy(-1, -widthAt(column - 1))))
      },
      new KeyStroke(KeyType.ArrowRight) -> atTextCursor { column =>
        ZIO.when(column < buffer.length)(textCursorRef.update(_.offsetColumnBy(1, widthAt(column))))
      }
    )

  private def moveCommandCursor(delta: Int): UIO[EventResult] =
    searchResultsRef.get.flatMap { results =>
      commandCursorRef.update(cursor => ((cursor + delta) min (results.previews.length - 1)) max 0)
    }.as(EventResult.Success)

  // Shows an older (positive `delta`) or newer input that was run
  private def recallInput(delta: Int): UIO[EventResult] =
    (for {
      input   <- ZIO.succeed(buffer.toString)
      history <- inputHistoryRef.updateAndGet(_.saveDraft(input))
      _       <- ZIO.foreachDiscard(history.step(delta, input)) { text =>
             ZIO.succeed(buffer.replace(0, buffer.length, text)) *>
               textCursorRef.set(TextCursor.unit.offsetColumnBy(text.length, text.map(TextUtils.charWidth).sum))
           }
    } yield ()).as(EventResult.Success)

  private def atTextCursor(f: Int => UIO[Any]): UIO[EventResult] =
    textCursorRef.get.flatMap(cursor => f(cursor.logical.column)).as(EventResult.Success)

  private def widthAt(i: Int): Int = buffer.lift(i).map(TextUtils.charWidth).getOrElse(0)

  def reset: URIO[Env, Unit] =
    for {
      _ <- commandCursorRef.set(0)
      _ <- textCursorRef.set(TextCursor.unit)
      _ <- searchResultsRef.getAndSet(SearchResults.empty).flatMap(_.release)
      _ = screen.clear()
      _ = buffer.clear()
    } yield ()

  def search(commands: Vector[Command[Any]], aliases: Map[String, List[String]])(
      searchTerm: String
  ): URIO[Env, Unit] = {
    val context = CommandContext(Language.detect(searchTerm), this, 1.0)

    // Uninterruptible once the search is done, so the debouncer can't drop (and leak) completed results
    ZIO.uninterruptibleMask { restore =>
      restore(Command.search(commands, aliases, searchTerm, context)).tap { r =>
        // TODO: Make resetCursorOnChange customizable
        commandCursorRef.set(0) *> searchResultsRef.getAndSet(r).flatMap(_.release)
      }
    }
      .flatMap(renderQueue.offer)
      .unit
  }

  def render(results: SearchResults[Any]): Task[Unit] =
    for {
      _             <- ZIO.succeed(screen.clear())
      commandCursor <- commandCursorRef.get
      size          <- terminalSize
      rows = size.getRows
      columns = size.getColumns
      _ <- ZIO.foldLeft(results.rendered.take(rows - 1))(Cursor(prompt.length, 1))((s, r) => printRendered(r, s))
      _ <- ZIO.when(results.previews.nonEmpty) {
             ZIO.attempt {
               val cursorRow = commandCursor + 1

               results.rendered.foldLeft((1, 1)) { case ((ci, di), d) =>
                 val plainText = d match {
                   case styled: Rendered.Styled => styled.plainText
                   case Rendered.Ansi(ansiStr)  => ansiStr.plainText
                 }

                 val lines = plainText.linesIterator.toList

                 val renderedLine =
                   if (ci == cursorRow)
                     fansi.Back.Green(" ").render
                   else
                     fansi.Back.Black(" ").render

                 lines.indices.foreach(offset => graphics.putCSIStyledString(0, di + offset, renderedLine))

                 (ci + 1, di + lines.length)
               }
             }
           }
      placeholder = if (buffer.isEmpty) Color.Black(" Search").overlay(Bold.On) else Str("")
      _ <- putAnsiStr(0, 0, Color.Cyan("> ") ++ placeholder)
      bufferDisplay = buffer.toString.takeRight(columns - prompt.length)
      _          <- putAnsiStr(prompt.length, 0, Color.White(bufferDisplay))
      textCursor <- textCursorRef.get
      _          <- ZIO.attempt(
             screen
               .setCursorPosition(new TerminalPosition(prompt.length + (textCursor.actual.column min columns), 0))
           )
      _ <- swapBuffer
    } yield ()

  def runSelected(results: SearchResults[Any], cursorIndex: Int): RIO[Env, Option[PreviewResult[Any]]] =
    ZIO.foreach(results.previews.lift(cursorIndex)) { preview =>
      inputHistoryRef.update(_.add(results.searchTerm)) *> (preview.moreResults match {
        case more: MoreResults.Remaining[Any] @unchecked if more.totalRemaining.forall(_ > 0) =>
          for {
            // TODO: Log defects (need file logging for this)
            _               <- preview.onRun.absorb.forkDaemon
            (results, rest) <- more.nextPage.mapError(_.toThrowable)
            _               <- showMore(results, rest.map(preview.moreResults))
          } yield ()

        case _ =>
          // TODO: Log defects (need file logging for this)
          preview.onRun.absorb.forkDaemon *> reset.when(preview.runOption != RunOption.RemainOpen)
      }).as(preview)
    }

  // `nextSource` is the "more" entry to show after the new results, if any remain
  def showMore[A](moreResults: Chunk[PreviewResult[A]], nextSource: Option[PreviewResult[A]]): RIO[Env, Unit] =
    for {
      cursorIndex   <- commandCursorRef.get
      searchResults <- searchResultsRef.updateAndGet { results =>
                         val (front, back) = results.previews.splitAt(cursorIndex)

                         val previews = front ++ moreResults ++ Chunk.fromIterable(nextSource) ++ back.drop(1)

                         results.copy(previews = previews)
                       }
      _ <- renderQueue.offer(searchResults)
    } yield ()

  def processEvent(commands: Vector[Command[Any]], aliases: Map[String, List[String]]): URIO[Env, EventResult] =
    (for {
      keyStroke       <- readInput
      previousResults <- searchResultsRef.get
      eventResult     <- keyHandlersRef.get.flatMap(_.getOrElse(keyStroke, ZIO.succeed(EventResult.Success)))
      _               <- ZIO.foreachDiscard(Option(keyStroke.getCharacter)) { c =>
             ZIO.when(!TerminalTextUtils.isControlCharacter(c)) {
               for {
                 cursor <- textCursorRef.getAndUpdate(_.offsetColumnBy(1, TextUtils.charWidth(c)))
                 _      <- ZIO.succeed(buffer.insert(cursor.logical.column, c))
               } yield ()
             }
           }
      searchTerm = buffer.toString
      // Render the user input change right away so there is immediate feedback. Rendering the new search results will
      // come later when they're ready.
      // TODO: Add option for re-rendering only the input textfield and so on. Or auto-detect that case
      // Updated in place, so search results stored meanwhile aren't overwritten by (already released) older ones
      _ <- ZIO.when(eventResult == EventResult.Success) {
             searchResultsRef.updateAndGet(_.copy(searchTerm = searchTerm)).flatMap(renderQueue.offer)
           }
      _ <- ZIO.when(previousResults.hasChange(searchTerm)) {
             // TODO: confirm if this flatMap(_.join) is still necessary (it used to be)
             searchDebouncer(search(commands, aliases)(searchTerm)).flatMap(_.join).forkDaemon
           }
    } yield eventResult).catchAll(t => ZIO.succeed(EventResult.UnexpectedError(t)))

  def readInput: Task[KeyStroke] =
    ZIO.attemptBlocking {
      terminal.readInput()
    }

  def terminalSize: Task[TerminalSize] =
    ZIO.attempt(terminal.getTerminalSize)

  def swapBuffer: Task[Unit] =
    ZIO.attempt(screen.refresh(RefreshType.DELTA))

  def putAnsiStr(str: Str): UIO[Unit] =
    textCursorRef.get.flatMap { cursor =>
      ZIO.succeed(graphics.putCSIStyledString(cursor.actual.column, cursor.actual.row, str.render))
    }

  def putAnsiStr(column: Int, row: Int, str: Str): UIO[Unit] =
    ZIO.succeed(graphics.putCSIStyledString(column, row, str.render))

  def putAnsiStrRaw(ansiString: String, cursor: Cursor): UIO[Unit] =
    ZIO.succeed(graphics.putCSIStyledString(cursor.column, cursor.row, ansiString))

  def printAnsiStr(string: Str, cursor: Cursor): UIO[Cursor] = {
    val lines = string.render.linesIterator.toVector
    ZIO
      .foreachDiscard(lines.zipWithIndex) { case (s, i) => putAnsiStrRaw(s, cursor + Cursor(0, i)) }
      .as(cursor + Cursor(0, lines.length))
  }

  def printRendered(rendered: Rendered, cursor: Cursor): UIO[Cursor] =
    rendered match {
      case Rendered.Ansi(ansiStr) => printAnsiStr(ansiStr, cursor)
      // TODO: Do a best effort conversion (i.e. preserve colors, but ignore font settings)
      case styled: Rendered.Styled => printAnsiStr(styled.plainText, cursor)
    }

  // TODO: Will probably also need to clear on resize size Delta rendering is used
//  terminal.addResizeListener()
}

object CliTerminal {

  def createNative: RIO[Scope & Conf, CliTerminal[Terminal]] =
    create {
      val terminalFactory = new DefaultTerminalFactory()

      ZIO.fromAutoCloseable(ZIO.attempt {
        terminalFactory.createHeadlessTerminal()
      })
    }

  private def create[T <: Terminal](managedTerminal: RIO[Scope, T]): RIO[Scope & Conf, CliTerminal[T]] =
    for {
      terminal         <- managedTerminal
      screen           <- ZIO.fromAutoCloseable(ZIO.attempt(new TerminalScreen(terminal)))
      graphics         <- ZIO.attempt(screen.newTextGraphics())
      commandCursorRef <- Ref.make(0)
      textCursorRef    <- Ref.make(TextCursor.unit)
      searchResultsRef <- Ref.make(SearchResults.empty[Any])
      keyHandlersRef   <- Ref.make(Map.empty[KeyStroke, URIO[Env, EventResult]])
      inputHistoryRef  <- Ref.make(InputHistory.empty)
      searchDebouncer  <- SearchDebouncer.make
      renderQueue      <- Queue.sliding[SearchResults[Any]](1)
    } yield CliTerminal(
      terminal,
      screen,
      graphics,
      commandCursorRef,
      textCursorRef,
      searchResultsRef,
      keyHandlersRef,
      inputHistoryRef,
      searchDebouncer,
      renderQueue,
      new StringBuilder()
    )
}
