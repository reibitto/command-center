package commandcenter.emulator.util

import java.net.URL

private[emulator] object AppIcon {
  val sizes: List[Int] = List(16, 24, 32, 48, 64, 128, 256, 512)

  def resource(size: Int): URL = {
    val path = s"/commandcenter/icons/app-$size.png"
    Option(getClass.getResource(path)).getOrElse(throw new IllegalStateException(s"Missing app icon: $path"))
  }
}
