package commandcenter.emulator.tray

import commandcenter.CCRuntime.Env
import zio.*

trait Tray {
  // Adds the icon if it isn't shown yet, otherwise only replaces its menu
  def show(menu: TrayMenu): Task[Unit]
  def hide: Task[Unit]
}

final case class TrayMenuItem(name: String, run: URIO[Env, Unit])

/** @param open
  *   Also runs when clicking the icon itself, on platforms where that doesn't
  *   open the menu
  */
final case class TrayMenu(open: TrayMenuItem, custom: Vector[TrayMenuItem], exit: TrayMenuItem) {

  // From top to bottom, with a separator between each group
  def groups: Vector[Vector[TrayMenuItem]] = Vector(Vector(open), custom, Vector(exit)).filter(_.nonEmpty)
}
