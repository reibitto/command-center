package commandcenter.emulator.swt.ui

import com.sun.jna.{Native, NativeLibrary, Pointer}
import com.sun.jna.platform.win32.{User32, WinUser}
import commandcenter.emulator.tray.{Tray, TrayMenu}
import commandcenter.emulator.util.AppIcon
import commandcenter.util.OS
import commandcenter.CCRuntime.Env
import org.eclipse.swt.graphics.{Image, ImageData, ImageDataProvider}
import org.eclipse.swt.widgets.{Display, Menu, MenuItem, Shell, TrayItem}
import org.eclipse.swt.SWT
import zio.*

import java.util.concurrent.{CountDownLatch, TimeUnit}
import scala.util.{Try, Using}

// The mutable state is only accessed on the UI thread
final class SwtTray(display: Display, shell: Shell, fork: URIO[Env, Any] => Unit) extends Tray {
  private var currentMenu: Option[TrayMenu] = None
  private var trayItem: Option[TrayItem] = None

  // Windows keeps showing the icon of an exited process until it's hovered over
  if (OS.os == OS.Windows)
    java.lang.Runtime.getRuntime.addShutdownHook(new Thread(() => {
      val removed = new CountDownLatch(1)

      Try {
        display.asyncExec { () =>
          dispose()
          removed.countDown()
        }
        removed.await(1, TimeUnit.SECONDS)
      }
      ()
    }))

  def show(menu: TrayMenu): Task[Unit] =
    ZIO.attempt(display.asyncExec { () =>
      currentMenu = Some(menu)
      if (trayItem.isEmpty) trayItem = createItem()
    })

  def hide: Task[Unit] = ZIO.attempt(display.asyncExec(() => dispose()))

  private def dispose(): Unit = {
    trayItem.foreach(_.dispose())
    trayItem = None
  }

  private def createItem(): Option[TrayItem] =
    // There's no tray in some environments (e.g. GTK 4)
    Option(display.getSystemTray).map { systemTray =>
      val image = createImage()
      val item = new TrayItem(systemTray, SWT.NONE)
      var popup = Option.empty[Menu]

      item.setToolTipText(shell.getText)
      item.setImage(image)

      // Built each time it's opened, so that a config reload never has to change a menu that's open
      item.addListener(
        SWT.MenuDetect,
        _ => {
          popup.foreach(_.dispose())
          popup = currentMenu.map(createPopup)
          popup.foreach(_.setVisible(true))
        }
      )

      // On macOS a click opens the menu instead, which SWT only does when there's no selection listener
      if (OS.os != OS.MacOS)
        item.addListener(SWT.Selection, _ => currentMenu.foreach(menu => fork(menu.open.run)))

      item.addListener(
        SWT.Dispose,
        _ => {
          popup.foreach(_.dispose())
          image.dispose()
        }
      )

      item
    }

  private def createPopup(menu: TrayMenu): Menu = {
    val popup = new Menu(shell, SWT.POP_UP)

    menu.groups.zipWithIndex.foreach { case (group, i) =>
      if (i > 0) new MenuItem(popup, SWT.SEPARATOR)

      group.foreach { entry =>
        val item = new MenuItem(popup, SWT.PUSH)
        item.setText(entry.name.replace("&", "&&"))
        item.addListener(SWT.Selection, _ => fork(entry.run))
      }
    }

    popup
  }

  private def createImage(): Image = {
    val baseSize = OS.os match {
      case OS.MacOS => 18
      // SWT may round the display's scaling, so ask Windows for the size it really uses (e.g. 24 at 150%)
      case OS.Windows =>
        val size = User32.INSTANCE.GetSystemMetrics(WinUser.SM_CXSMICON)
        AppIcon.traySizes.find(_ >= size).getOrElse(AppIcon.traySizes.last)
      case _ => 24
    }

    val provider: ImageDataProvider = zoom =>
      AppIcon.traySizes
        .find(_ * 100 == baseSize * zoom)
        .map(size => Using.resource(AppIcon.trayResource(size).openStream())(new ImageData(_)))
        .orNull

    val image = new Image(display, provider)
    if (AppIcon.isTrayTemplate) SwtTray.markAsTemplate(image)
    image
  }
}

object SwtTray {

  // SWT has no API for this. Its Cocoa classes don't exist on other platforms, hence the reflection.
  private def markAsTemplate(image: Image): Unit = {
    val nsImage = classOf[Image].getField("handle").get(image)
    val id = nsImage.getClass.getField("id").getLong(nsImage)
    val objc = NativeLibrary.getInstance("objc")
    val selector = objc.getFunction("sel_registerName").invokePointer(Array("setTemplate:"))

    objc.getFunction("objc_msgSend").invokeVoid(Array[AnyRef](new Pointer(id), selector, Byte.box(1)))
  }
}
