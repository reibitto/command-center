package commandcenter.emulator.swing.ui

import commandcenter.*
import commandcenter.command.*
import commandcenter.emulator.swing.event.KeyboardShortcutUtil
import commandcenter.emulator.swing.ui.SwingTerminal.onEdt
import commandcenter.emulator.util.{AnsiRun, AppIcon, WindowsIme}
import commandcenter.event.KeyModifier
import commandcenter.ui.{CCTheme, SearchDebouncer}
import commandcenter.util.{Debouncer, OS, WindowManager}
import commandcenter.util.RuntimeExtensions.*
import commandcenter.view.{Rendered, Style}
import commandcenter.CCRuntime.Env
import zio.*

import java.awt.*
import java.awt.event.{InputEvent, KeyAdapter, KeyEvent}
import javax.imageio.ImageIO
import javax.swing.*
import javax.swing.plaf.basic.BasicScrollBarUI
import javax.swing.text.{DefaultStyledDocument, SimpleAttributeSet, StyleConstants, StyleContext}
import scala.jdk.CollectionConverters.*
import scala.util.Try

final case class SwingTerminal(
    commandCursorRef: Ref[Int],
    searchResultsRef: Ref[SearchResults[Any]],
    searchDebouncer: Debouncer[Env, Nothing, Unit],
    closePromise: Promise[Nothing, Unit]
)(implicit runtime: Runtime[Env])
    extends BaseGuiTerminal {
  val terminalType: TerminalType = TerminalType.Swing

  protected val tray: SwingTray = new SwingTray("Command Center", runtime.unsafeFork(_))

  val theme = CCTheme.default
  val document = new DefaultStyledDocument
  val context = new StyleContext
  val frame = new JFrame("Command Center")

  val preferredFont = runtime.unsafeRunOrThrow(getPreferredFont)

  frame.setBackground(theme.background)
  frame.setFocusable(false)
  frame.setUndecorated(true)

  locally {
    val icons = AppIcon.sizes.map(size => ImageIO.read(AppIcon.resource(size)))
    frame.setIconImages(icons.asJava)

    // macOS ignores window icons and takes the Dock icon from Taskbar instead.
    if (Taskbar.isTaskbarSupported && Taskbar.getTaskbar.isSupported(Taskbar.Feature.ICON_IMAGE))
      Taskbar.getTaskbar.setIconImage(icons.maxBy(_.getWidth))
  }

  frame.getContentPane.setLayout(new BorderLayout())
  frame.getRootPane.setBorder(BorderFactory.createMatteBorder(1, 1, 1, 1, CCTheme.default.darkGray))

  val inputTextField = new ZTextField
  inputTextField.setFont(preferredFont)
  inputTextField.setBorder(BorderFactory.createEmptyBorder(5, 10, 5, 10))
  inputTextField.setBackground(theme.background)
  inputTextField.setForeground(theme.foreground)
  inputTextField.setCaretColor(theme.foreground)
  // Enable ability to detect Tab key presses
  inputTextField.setFocusTraversalKeys(KeyboardFocusManager.FORWARD_TRAVERSAL_KEYS, java.util.Collections.emptySet())
  frame.getContentPane.add(inputTextField, BorderLayout.NORTH)

  val outputTextPane = new JTextPane(document)
  outputTextPane.setFont(preferredFont)
  outputTextPane.setBorder(BorderFactory.createEmptyBorder(5, 0, 5, 10))

  outputTextPane.setBackground(theme.background)
  outputTextPane.setForeground(theme.foreground)
//  outputTextPane.setCaretColor(Color.RED) // TODO: Make caret color configurable
  outputTextPane.setEditable(false)

  val outputScrollPane = new JScrollPane(
    outputTextPane,
    ScrollPaneConstants.VERTICAL_SCROLLBAR_AS_NEEDED,
    ScrollPaneConstants.HORIZONTAL_SCROLLBAR_NEVER
  ) {

    override def getPreferredSize: Dimension =
      runtime.unsafeRunOrThrow {
        for {
          config              <- Conf.config
          preferredFrameWidth <- getPreferredFrameWidth
          searchResults       <- searchResultsRef.get
          height = if (searchResults.previews.isEmpty) 0
                   else
                     outputTextPane.getPreferredSize.height min config.display.maxHeight
        } yield new Dimension(preferredFrameWidth, height)
      }
  }
  outputScrollPane.setBorder(BorderFactory.createEmptyBorder())
  outputScrollPane.getViewport.setBackground(theme.background)
  frame.getContentPane.setBackground(theme.background)

  outputScrollPane.getVerticalScrollBar.setUI(new BasicScrollBarUI() {

    val emptyButton: JButton = {
      val button = new JButton()
      button.setPreferredSize(new Dimension(0, 0))
      button.setMinimumSize(new Dimension(0, 0))
      button.setMaximumSize(new Dimension(0, 0))
      button
    }

    override def createDecreaseButton(orientation: Int): JButton = emptyButton
    override def createIncreaseButton(orientation: Int): JButton = emptyButton

    override protected def configureScrollBarColors(): Unit = {
      thumbColor = new Color(50, 50, 50)
      thumbDarkShadowColor = new Color(30, 30, 30)
      thumbHighlightColor = new Color(90, 90, 90)
      thumbLightShadowColor = new Color(70, 70, 70)
      trackColor = Color.BLACK
      trackHighlightColor = Color.LIGHT_GRAY
    }
  })

  frame.getContentPane.add(outputScrollPane, BorderLayout.CENTER)

  inputTextField.addOnChangeListener(_ => onInputChanged(inputTextField.getText))

  override protected def render(searchResults: SearchResults[Any]): URIO[Env, Unit] =
    commandCursorRef.get.map { commandCursor =>
      SwingUtilities.invokeLater { () =>
        document.remove(0, document.getLength)

        // If the frame isn't visible, trying to insert into the document will throw an exception
        if (frame.isVisible) {
          var scrollToPosition: Int = 0

          def renderBar(rowIndex: Int): Unit = {
            val barStyle = new SimpleAttributeSet()

            if (rowIndex == commandCursor)
              StyleConstants.setBackground(barStyle, CCTheme.default.green)
            else
              StyleConstants.setBackground(barStyle, CCTheme.default.darkGray)

            document.insertString(document.getLength, " ", barStyle)
            document.insertString(document.getLength, " ", null)
          }

          searchResults.rendered.zipWithIndex.foreach { case (r, row) =>
            r match {
              case Rendered.Styled(segments) =>
                renderBar(row)

                if (row < commandCursor)
                  scrollToPosition += segments.map(_.text.length).sum + 3

                segments.foreach { styledText =>
                  val style = new SimpleAttributeSet()

                  styledText.styles.foreach {
                    case Style.Bold                   => StyleConstants.setBold(style, true)
                    case Style.Underline              => StyleConstants.setUnderline(style, true)
                    case Style.Italic                 => StyleConstants.setItalic(style, true)
                    case Style.ForegroundColor(color) => StyleConstants.setForeground(style, color)
                    case Style.BackgroundColor(color) => StyleConstants.setBackground(style, color)
                    case Style.FontFamily(fontFamily) => StyleConstants.setFontFamily(style, fontFamily)
                    case Style.FontSize(fontSize)     => StyleConstants.setFontSize(style, fontSize)
                  }

                  document.insertString(document.getLength, styledText.text, style)
                }

                if (row < searchResults.rendered.length - 1)
                  document.insertString(document.getLength, "\n", null)

              case ar: Rendered.Ansi =>
                renderBar(row)

                if (row < commandCursor)
                  scrollToPosition += ar.ansiStr.length + 3

                val renderStr = if (row < searchResults.rendered.length - 1) ar.ansiStr ++ "\n" else ar.ansiStr

                AnsiRun.runs(renderStr).foreach { run =>
                  val foreground = theme.fromFansiColorCode(run.foreground)
                  val background = theme.fromFansiColorCode(run.background)

                  // Don't bother wastefully creating a style object
                  val style =
                    if (foreground.isEmpty && background.isEmpty) null
                    else {
                      val style = new SimpleAttributeSet()
                      foreground.foreach(StyleConstants.setForeground(style, _))
                      background.foreach(StyleConstants.setBackground(style, _))
                      style
                    }

                  document.insertString(document.getLength, run.text, style)
                }
            }
          }

          outputTextPane.setCaretPosition(scrollToPosition)
        }

        frame.pack()
      }
    }

  protected def updateInput(f: String => Option[String]): UIO[Unit] =
    onEdt {
      f(inputTextField.getText).foreach { text =>
        inputTextField.setText(text)
        inputTextField.setCaretPosition(text.length)
      }
    }.orDie

  def reset: URIO[Env, Unit] =
    for {
      _ <- commandCursorRef.set(0)
      _ <- onEdt {
             inputTextField.setText("")
             document.remove(0, document.getLength)
           }.orDie
      _ <- replaceResults(SearchResults.empty)
    } yield ()

  inputTextField.addZKeyListener(new ZKeyAdapter {
    // Enter/Escape pressed outside IME composition. The IME can swallow the press (committing or cancelling the
    // composition) but still let the release through, so releases only act on a press recorded here. EDT-only.
    private var pressedActionKey: Option[Int] = None
    // Modifiers held when Enter was pressed, so they still count if released before Enter
    private var enterModifiers: Set[KeyModifier] = Set.empty

    override def keyReleased(e: KeyEvent): URIO[Env, Unit] = {
      val pressed = pressedActionKey.contains(e.getKeyCode)
      if (pressed) pressedActionKey = None

      e.getKeyCode match {
        case KeyEvent.VK_ENTER if pressed =>
          onRelease(runSelected(enterModifiers))

        case KeyEvent.VK_ESCAPE if pressed =>
          onRelease(resetAndHide)

        case _ => ZIO.unit
      }
    }

    override def keyPressed(e: KeyEvent): URIO[Env, Unit] =
      e.getKeyCode match {
        case KeyEvent.VK_ENTER | KeyEvent.VK_ESCAPE if inputTextField.isComposing =>
          ZIO.unit

        case KeyEvent.VK_ENTER =>
          pressedActionKey = Some(KeyEvent.VK_ENTER)
          enterModifiers = KeyboardShortcutUtil.fromKeyEvent(e).modifiers
          onPress(runSelected(enterModifiers))

        case KeyEvent.VK_ESCAPE =>
          pressedActionKey = Some(KeyEvent.VK_ESCAPE)
          onPress(resetAndHide)

        case KeyEvent.VK_UP | KeyEvent.VK_DOWN if e.isShiftDown =>
          e.consume()
          recallInput(if (e.getKeyCode == KeyEvent.VK_UP) 1 else -1).unless(inputTextField.isComposing).unit

        case KeyEvent.VK_DOWN =>
          e.consume() // Not ideal to have it outside the for-comprehension, but wrapping this in UIO will not work

          // TODO: Add `renderSelectionCursor` optimization here too (refer to SwtTerminal)
          moveCursorAndRender(1)

        case KeyEvent.VK_UP =>
          e.consume() // Not ideal to have it outside the for-comprehension, but wrapping this in UIO will not work

          moveCursorAndRender(-1)

        case _ => runShortcut(KeyboardShortcutUtil.fromKeyEvent(e))
      }
  })

  private def moveCursorAndRender(delta: Int): URIO[Env, Unit] =
    moveCursor(delta).flatMap { case (previousCursor, cursor) =>
      searchResultsRef.get.flatMap(render).when(previousCursor != cursor).unit
    }

  private def hwnd: Long = WindowsIme.windowHandle(frame)

  if (OS.os == OS.Windows) {
    inputTextField.addKeyListener(new KeyAdapter {
      private var suppressTyped = false

      override def keyPressed(e: KeyEvent): Unit = {
        val commandModifier =
          (e.getModifiersEx & (InputEvent.CTRL_DOWN_MASK | InputEvent.ALT_DOWN_MASK | InputEvent.META_DOWN_MASK)) != 0
        // Java letter and digit key codes are the same as Windows virtual-key codes
        if (!inputTextField.isComposing && WindowsIme.resendIfBypassed(hwnd, e.getKeyCode, commandModifier)) {
          e.consume()
          suppressTyped = true
        }
      }

      override def keyTyped(e: KeyEvent): Unit =
        if (suppressTyped) {
          suppressTyped = false
          e.consume()
        }
    })
  }

  frame.setDefaultCloseOperation(WindowConstants.EXIT_ON_CLOSE)

  frame.setMinimumSize(new Dimension(runtime.unsafeRunOrThrow(getPreferredFrameWidth), 20))
  frame.pack()

  // `System.exit` would deadlock here: it waits for `ZIOApp` to shut down, which waits for the fiber that called it
  protected def exit: UIO[Unit] = closePromise.succeed(()).unit

  def open: RIO[Env, Unit] =
    for {
      conf <- Conf.config
      _    <- onEdt {
             val bounds =
               GraphicsEnvironment.getLocalGraphicsEnvironment.getDefaultScreenDevice.getDefaultConfiguration.getBounds

             val x = (bounds.width - frame.getWidth) / 2

             frame.setLocation(x + conf.display.offsetX, conf.display.offsetY)
             frame.setVisible(true)
           }
    } yield ()

  protected def hideWindow: URIO[Conf, Unit] =
    for {
      keepOpen <- Conf.get(_.general.keepOpen)
      _        <- if (keepOpen)
             WindowManager.switchFocusToPreviousActiveWindow.ignore
           else
             onEdt(frame.setVisible(false)).orDie
    } yield ()

  def activate: Task[Unit] =
    OS.os match {
      // AWT queues this behind showing the window. macOS ignores it if the app is still being unhidden.
      case OS.MacOS => onEdt(Desktop.getDesktop.requestForeground(true))
      case _        =>
        onEdt {
          frame.toFront()
          frame.requestFocus()
          inputTextField.requestFocusInWindow()
        }.unit.orDie
    }

  def opacity: RIO[Env, Float] = onEdt(frame.getOpacity)

  def setOpacity(opacity: Float): RIO[Env, Unit] =
    onEdt(frame.setOpacity(opacity)).whenZIO(isOpacitySupported).unit

  def isOpacitySupported: URIO[Env, Boolean] =
    ZIO
      .attempt(
        GraphicsEnvironment.getLocalGraphicsEnvironment.getDefaultScreenDevice
          .isWindowTranslucencySupported(GraphicsDevice.WindowTranslucency.TRANSLUCENT)
      )
      .orElseSucceed(false)

  def size: RIO[Env, Dimension] = onEdt(frame.getSize)

  def setSize(width: Int, maxHeight: Int): RIO[Env, Unit] = ZIO.unit

  def reload: RIO[Env, Unit] =
    for {
      config <- Conf.reload
      _      <- setOpacity(config.display.opacity)
      font   <- getPreferredFont
      _      <- ZIO.succeed {
             SwingUtilities.invokeLater { () =>
               inputTextField.setFont(font)
               outputTextPane.setFont(font)
             }
           }
      _ <- updateTray
    } yield ()

  def getPreferredFont: URIO[Conf, Font] = {
    def fallbackFont = new Font("Monospaced", Font.PLAIN, 14)

    def toAwtFont(font: FontConfig): Font =
      new Font(font.name, (if (font.bold) Font.BOLD else 0) | (if (font.italic) Font.ITALIC else 0), font.size)

    // Config sizes are points (as SWT treats them), but AWT treats font sizes as pixels at 72 DPI. Windows and Linux
    // use 96 logical DPI, so convert to match SWT's rendered size.
    def pointsToAwtSize(font: Font): Font =
      if (OS.os == OS.MacOS) font
      else font.deriveFont(math.round(font.getSize2D * 96f / 72f).toFloat)

    (for {
      fonts              <- Conf.get(_.display.fonts)
      installedFontNames <-
        ZIO.attempt(
          GraphicsEnvironment.getLocalGraphicsEnvironment.getAvailableFontFamilyNames.map(_.toLowerCase).toSet
        )
      font = fonts.find(f => installedFontNames.contains(f.name.toLowerCase)).fold(fallbackFont)(toAwtFont)
    } yield pointsToAwtSize(font)).orElseSucceed(pointsToAwtSize(fallbackFont))
  }

  def getPreferredFrameWidth: URIO[Conf, Int] =
    for {
      width       <- Conf.get(_.display.width)
      screenWidth <-
        ZIO
          .attempt(
            GraphicsEnvironment.getLocalGraphicsEnvironment.getDefaultScreenDevice.getDefaultConfiguration.getBounds.width
          )
          .orElseSucceed(width)
    } yield width min screenWidth
}

object SwingTerminal {

  // Runs `f` on the EDT and waits for it. Runs inline if already on the EDT, where waiting would deadlock.
  private[ui] def onEdt[A](f: => A): Task[A] =
    ZIO.suspendSucceed {
      if (SwingUtilities.isEventDispatchThread) ZIO.attempt(f)
      else ZIO.async[Any, Throwable, A](cb => SwingUtilities.invokeLater(() => cb(Exit.fromTry(Try(f)))))
    }

  def create: RIO[Scope & Env, SwingTerminal] =
    for {
      runtime          <- ZIO.runtime[Env]
      searchDebouncer  <- SearchDebouncer.make
      commandCursorRef <- Ref.make(0)
      searchResultsRef <- Ref.make(SearchResults.empty[Any])
      closePromise     <- Promise.make[Nothing, Unit]
      swingTerminal    <-
        ZIO.acquireRelease(
          ZIO.succeed(new SwingTerminal(commandCursorRef, searchResultsRef, searchDebouncer, closePromise)(runtime))
        )(t =>
          // Don't block on dispose: during JVM shutdown the AWT toolkit thread is gone, so a blocking dispose hangs
          // the shutdown hook (e.g. on Ctrl-C) forever.
          ZIO.succeed(SwingUtilities.invokeLater(() => t.frame.dispose()))
        )
      _ <- swingTerminal.init
    } yield swingTerminal
}
