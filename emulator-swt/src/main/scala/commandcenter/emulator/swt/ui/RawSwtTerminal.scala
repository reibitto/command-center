package commandcenter.emulator.swt.ui

import commandcenter.{CCConfig, FontConfig}
import commandcenter.emulator.util.AppIcon
import commandcenter.ui.CCTheme
import commandcenter.util.OS
import org.eclipse.swt.custom.StyledText
import org.eclipse.swt.graphics.{Color, Font, FontData, Image}
import org.eclipse.swt.layout.{GridData, GridLayout}
import org.eclipse.swt.widgets.{Display, Shell, Text}
import org.eclipse.swt.SWT

import scala.collection.mutable
import scala.util.control.NonFatal
import scala.util.Using

class RawSwtTerminal(val initialConfig: CCConfig) {
  val display = new Display()
  val shell = new Shell(display, SWT.MODELESS | SWT.DOUBLE_BUFFERED)

  if (OS.os == OS.Windows) {
    display.setData("org.eclipse.swt.internal.win32.useDarkModeExplorerTheme", true)
  }

  val theme = CCTheme.default

  def toSwtColor(c: java.awt.Color): Color = new Color(display, c.getRed, c.getGreen, c.getBlue)

  val background = toSwtColor(theme.background)
  val foreground = toSwtColor(theme.foreground)
  val black = toSwtColor(theme.black)
  val red = toSwtColor(theme.red)
  val green = toSwtColor(theme.green)
  val yellow = toSwtColor(theme.yellow)
  val blue = toSwtColor(theme.blue)
  val magenta = toSwtColor(theme.magenta)
  val cyan = toSwtColor(theme.cyan)
  val lightGray = toSwtColor(theme.lightGray)
  val darkGray = toSwtColor(theme.darkGray)
  val lightRed = toSwtColor(theme.lightRed)
  val lightGreen = toSwtColor(theme.lightGreen)
  val lightYellow = toSwtColor(theme.lightYellow)
  val lightBlue = toSwtColor(theme.lightBlue)
  val lightMagenta = toSwtColor(theme.lightMagenta)
  val lightCyan = toSwtColor(theme.lightCyan)
  val white = toSwtColor(theme.white)

  private val swtColorsByAwtColor: Map[java.awt.Color, Color] = Map(
    theme.black -> black,
    theme.red -> red,
    theme.green -> green,
    theme.yellow -> yellow,
    theme.blue -> blue,
    theme.magenta -> magenta,
    theme.cyan -> cyan,
    theme.lightGray -> lightGray,
    theme.darkGray -> darkGray,
    theme.lightRed -> lightRed,
    theme.lightGreen -> lightGreen,
    theme.lightYellow -> lightYellow,
    theme.lightBlue -> lightBlue,
    theme.lightMagenta -> lightMagenta,
    theme.lightCyan -> lightCyan,
    theme.white -> white
  )

  def fromFansiColorCode(colorCode: Int): Option[Color] =
    theme.fromFansiColorCode(colorCode).flatMap(swtColorsByAwtColor.get)

  val font = getPreferredFont(initialConfig.display.fonts)

  val preferredFrameWidth: Int = initialConfig.display.width min display.getBounds.width

  shell.setText("Command Center")

  locally {
    val icons = AppIcon.sizes.map(size => Using.resource(AppIcon.resource(size).openStream())(new Image(display, _)))
    shell.setImages(icons.toArray)
    // SWT images are native resources, so they're released with the shell.
    shell.addListener(SWT.Dispose, _ => icons.foreach(_.dispose()))
  }

  shell.setMinimumSize(preferredFrameWidth, 0)

  shell.setBackground(background)
  shell.setForeground(foreground)

  val layout = new GridLayout()
  layout.numColumns = 1

  val inputBoxGridData = new GridData()
  inputBoxGridData.horizontalAlignment = GridData.FILL
  inputBoxGridData.grabExcessHorizontalSpace = true

  shell.setLayout(layout)

  val inputBox = new Text(shell, SWT.NONE)
  inputBox.setFont(font)
  inputBox.setLayoutData(inputBoxGridData)
  inputBox.setBackground(background)
  inputBox.setForeground(foreground)

  val outputBoxGridData = new GridData()
  outputBoxGridData.exclude = true
  outputBoxGridData.verticalAlignment = GridData.FILL
  outputBoxGridData.horizontalAlignment = GridData.FILL
  outputBoxGridData.grabExcessVerticalSpace = true
  outputBoxGridData.grabExcessHorizontalSpace = true

  val outputBox = new StyledText(shell, SWT.WRAP | SWT.V_SCROLL)
  // Setting `setAlwaysShowScrollBars` to `false` works, but it can cause annoying flickering issues when redrawing in
  // certain environments. We could consider making this a config option and setting the default value to `true`.
  outputBox.setAlwaysShowScrollBars(true)
  outputBox.setFont(font)
  outputBox.setBackground(background)
  outputBox.setForeground(foreground)
  outputBox.setEditable(false)
  outputBox.setLayoutData(outputBoxGridData)

  shell.pack()

  // A throwing asyncExec runnable surfaces here; report it and keep the UI loop alive.
  def loop(onError: Throwable => Unit): Unit = {
    while (!shell.isDisposed)
      try
        if (!display.readAndDispatch()) display.sleep()
      catch {
        case NonFatal(t) => onError(t)
      }

    display.dispose()
  }

  // UI-thread only. Kept for the life of the app since only a handful of styled fonts are ever used.
  private val styledFonts = mutable.Map.empty[FontData, Font]

  /** The output font with the given parts replaced. */
  def styledFont(family: Option[String], size: Option[Int], style: Int): Font = {
    val base = outputBox.getFont.getFontData.head
    val fontData = new FontData(family.getOrElse(base.getName), size.getOrElse(base.getHeight), style)
    styledFonts.getOrElseUpdate(fontData, new Font(display, fontData))
  }

  def getPreferredFont(fonts: List[FontConfig]): Font = {
    val installedFontNames =
      (display.getFontList(null, false).toSet ++ display.getFontList(null, true).toSet).map(_.getName.toLowerCase)

    fonts
      .find(f => installedFontNames.contains(f.name.toLowerCase))
      .map(f => new Font(display, f.name, f.size, SWT.NORMAL))
      .getOrElse {
        new Font(display, "Monospaced", 14, SWT.NORMAL)
      }
  }
}
