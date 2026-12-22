package commandcenter.emulator.util

import commandcenter.util.OS

import java.net.URL

private[emulator] object AppIcon {
  val sizes: List[Int] = List(16, 24, 32, 48, 64, 128, 256, 512)

  def resource(size: Int): URL = load(s"app-$size.png")

  // macOS expects a template image in the menu bar: it ignores the colors and picks one that fits the wallpaper
  val isTrayTemplate: Boolean = OS.os == OS.MacOS

  val traySizes: List[Int] = if (isTrayTemplate) List(18, 36) else sizes

  def trayResource(size: Int): URL = if (isTrayTemplate) load(s"tray-template-$size.png") else resource(size)

  private def load(name: String): URL = {
    val path = s"/commandcenter/icons/$name"
    Option(getClass.getResource(path)).getOrElse(throw new IllegalStateException(s"Missing app icon: $path"))
  }
}
