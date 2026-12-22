package commandcenter.emulator.swing.ui

import commandcenter.emulator.swing.ui.SwingTerminal.onEdt
import commandcenter.emulator.tray.{Tray, TrayMenu}
import commandcenter.emulator.util.AppIcon
import commandcenter.util.OS
import commandcenter.CCRuntime.Env
import zio.*

import java.awt.{MenuItem, PopupMenu, SystemTray, TrayIcon}
import java.awt.event.{MouseAdapter, MouseEvent}
import java.awt.image.BaseMultiResolutionImage
import javax.imageio.ImageIO
import javax.swing.SwingUtilities

// The mutable state is only accessed on the EDT
final class SwingTray(tooltip: String, fork: URIO[Env, Any] => Unit) extends Tray {
  private var currentMenu: Option[TrayMenu] = None
  private var trayIcon: Option[TrayIcon] = None

  def show(menu: TrayMenu): Task[Unit] =
    onEdt {
      currentMenu = Some(menu)

      if (trayIcon.isEmpty && SystemTray.isSupported) {
        val icon = createIcon()
        SystemTray.getSystemTray.add(icon)
        trayIcon = Some(icon)
      }

      trayIcon.foreach(_.setPopupMenu(createPopup(menu)))
    }

  def hide: Task[Unit] =
    onEdt {
      trayIcon.foreach(SystemTray.getSystemTray.remove)
      trayIcon = None
    }

  private def createIcon(): TrayIcon = {
    // Has to be set before AWT's first tray icon is created
    if (AppIcon.isTrayTemplate) java.lang.System.setProperty("apple.awt.enableTemplateImages", "true")

    val images = AppIcon.traySizes.map(size => ImageIO.read(AppIcon.trayResource(size)))
    val icon = new TrayIcon(new BaseMultiResolutionImage(images*), tooltip)
    // The template image already has the right size for macOS, and scaling it makes it blurry
    icon.setImageAutoSize(!AppIcon.isTrayTemplate)

    // On macOS a click opens the menu instead
    if (OS.os != OS.MacOS)
      icon.addMouseListener(new MouseAdapter {
        override def mouseClicked(e: MouseEvent): Unit =
          if (SwingUtilities.isLeftMouseButton(e)) currentMenu.foreach(menu => fork(menu.open.run))
      })

    icon
  }

  private def createPopup(menu: TrayMenu): PopupMenu = {
    val popup = new PopupMenu()

    menu.groups.zipWithIndex.foreach { case (group, i) =>
      if (i > 0) popup.addSeparator()

      group.foreach { entry =>
        val item = new MenuItem(entry.name)
        item.addActionListener(_ => fork(entry.run))
        popup.add(item)
      }
    }

    popup
  }
}
