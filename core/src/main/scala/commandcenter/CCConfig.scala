package commandcenter

import com.typesafe.config.{Config as TypesafeConfig, ConfigFactory}
import commandcenter.command.{Command, CommandPlugin}
import commandcenter.config.ConfigParserExtensions.*
import commandcenter.config.Decoders.*
import commandcenter.event.{KeyCode, KeyModifier, KeyboardShortcut}
import commandcenter.util.OS
import commandcenter.CCRuntime.Env
import enumeratum.{CirceEnum, Enum, EnumEntry}
import enumeratum.EnumEntry.LowerCamelcase
import io.circe.{Decoder, DecodingFailure}
import zio.*

import java.io.File
import scala.concurrent.duration.Duration as ScalaDuration

final case class CCConfig(
    commands: Vector[Command[Any]],
    aliases: Map[String, List[String]],
    general: GeneralConfig,
    display: DisplayConfig,
    keyboard: KeyboardConfig,
    globalActions: Vector[GlobalAction],
    tray: TrayConfig
)

object CCConfig {

  def defaultConfigFile: UIO[File] =
    envConfigFile.orElse(homeConfigFile).orElseSucceed(new File("application.conf"))

  def load: ZIO[Scope & Env, Throwable, CCConfig] =
    defaultConfigFile.tap(file => ZIO.logDebug(s"Loading config file at ${file.getAbsolutePath}")).flatMap(load)

  def load(file: File): ZIO[Scope & Env, Throwable, CCConfig] =
    ZIO.attemptBlocking(ConfigFactory.parseFile(file)).flatMap(loadFrom)

  def loadFrom(config: TypesafeConfig): ZIO[Scope & Env, Exception, CCConfig] =
    for {
      commands       <- CommandPlugin.loadAll(config, "commands")
      aliases        <- ZIO.fromEither(config.as[Map[String, List[String]]]("aliases"))
      generalConfig  <- ZIO.fromEither(config.as[GeneralConfig]("general"))
      displayConfig  <- ZIO.fromEither(config.as[DisplayConfig]("display"))
      keyboardConfig <- ZIO.fromEither(config.as[KeyboardConfig]("keyboard"))
      globalActions  <- ZIO.fromEither(config.get[Vector[GlobalAction]]("globalActions"))
      trayConfig     <- if (config.hasPath("tray")) ZIO.fromEither(config.as[TrayConfig]("tray"))
                    else ZIO.succeed(TrayConfig.default)
    } yield CCConfig(
      commands.toVector,
      aliases,
      generalConfig,
      displayConfig,
      keyboardConfig,
      globalActions.filter(_.shortcut.nonEmpty),
      trayConfig
    )

  private def envConfigFile: ZIO[Any, Option[SecurityException], File] =
    zio.System.env("COMMAND_CENTER_CONFIG_PATH").some.map { configPath =>
      val file = new File(configPath)
      if (file.isDirectory) new File(file, "application.conf") else file
    }

  private def homeConfigFile: ZIO[Any, Option[Throwable], File] =
    zio.System
      .propertyOrElse("user.home", "")
      .asSomeError
      .map(new File(_, "/.command-center/application.conf"))
      .filterOrFail(_.exists())(None)
}

final case class GeneralConfig(
    debounceDelay: Duration,
    opTimeout: Option[Duration],
    /** If defined the window will be opened again after the specified delay has
      * elapsed. This is used as a hack to get around apps/games that do weird
      * things like steal focus or force "always on top".
      */
    reopenDelay: Option[Duration],
    hideOnKeyRelease: Boolean,
    keepOpen: Boolean
) {
  def opTimeoutOrDefault: Duration = opTimeout.getOrElse(10.seconds)
}

object GeneralConfig {

  implicit val decoder: Decoder[GeneralConfig] =
    Decoder.instance { c =>
      for {
        debounceDelay    <- c.get[ScalaDuration]("debounceDelay")
        opTimeout        <- c.get[Option[ScalaDuration]]("opTimeout")
        reopenDelay      <- c.get[Option[ScalaDuration]]("reopenDelay")
        hideOnKeyRelease <- c.getOrElse("hideOnKeyRelease")(false)
        keepOpen         <- c.getOrElse("keepOpen")(false)
      } yield GeneralConfig(
        Duration.fromScala(debounceDelay),
        opTimeout.map(Duration.fromScala),
        reopenDelay.map(Duration.fromScala),
        hideOnKeyRelease,
        keepOpen
      )
    }
}

final case class DisplayConfig(
    width: Int,
    maxHeight: Int,
    offsetX: Int,
    offsetY: Int,
    opacity: Float,
    alternateOpacity: Option[Float],
    fonts: List[FontConfig]
)

object DisplayConfig {

  implicit val decoder: Decoder[DisplayConfig] = Decoder.instance { c =>
    for {
      width            <- c.get[Int]("width")
      maxHeight        <- c.get[Int]("maxHeight")
      offsetX          <- c.getOrElse("offsetX")(0)
      offsetY          <- c.getOrElse("offsetY")(0)
      opacity          <- c.get[Float]("opacity")
      alternateOpacity <- c.get[Option[Float]]("alternateOpacity")
      fonts            <- c.get[List[FontConfig]]("fonts")
    } yield DisplayConfig(width, maxHeight, offsetX, offsetY, opacity, alternateOpacity, fonts)
  }
}

// Not `java.awt.Font`, since the CLI's native image can't load AWT on macOS
final case class FontConfig(name: String, size: Int, bold: Boolean, italic: Boolean)

object FontConfig {

  implicit val decoder: Decoder[FontConfig] = Decoder.instance { c =>
    for {
      name           <- c.get[String]("name")
      size           <- c.get[Int]("size")
      style          <- c.get[Option[String]]("style")
      (bold, italic) <- style.map(_.trim.toLowerCase) match {
                          case None | Some("plain")                => Right((false, false))
                          case Some("bold")                        => Right((true, false))
                          case Some("italic")                      => Right((false, true))
                          case Some("bold italic" | "italic bold") => Right((true, true))
                          case Some(other)                         =>
                            Left(DecodingFailure(s"Unknown font style: $other", c.history))
                        }
    } yield FontConfig(name, size, bold, italic)
  }
}

final case class KeyboardConfig(
    openShortcut: KeyboardShortcut,
    suspendShortcut: Option[String],
    outputLookupShortcut: KeyboardShortcut
)

object KeyboardConfig {

  implicit val decoder: Decoder[KeyboardConfig] = Decoder.instance { c =>
    for {
      openShortcut <-
        c.get[KeyboardShortcut](s"openShortcut_${OS.os.entryName}").orElse(c.get[KeyboardShortcut]("openShortcut"))
      suspendShortcut      <- c.get[Option[String]]("suspendShortcut")
      outputLookupShortcut <-
        c.getOrElse("outputLookupShortcut")(KeyboardShortcut(KeyCode.E, Set(KeyModifier.Alt)))
    } yield KeyboardConfig(openShortcut, suspendShortcut, outputLookupShortcut)
  }
}

final case class TrayConfig(enabled: Boolean, items: Vector[TrayItemConfig])

object TrayConfig {
  val default: TrayConfig = TrayConfig(enabled = true, items = Vector.empty)

  implicit val decoder: Decoder[TrayConfig] = Decoder.instance { c =>
    for {
      enabled <- c.getOrElse("enabled")(default.enabled)
      items   <- c.getOrElse("items")(default.items)
    } yield TrayConfig(enabled, items)
  }
}

/** @param command
  *   Anything that can be typed into Command Center, including aliases
  */
final case class TrayItemConfig(name: String, command: String)

object TrayItemConfig {

  implicit val decoder: Decoder[TrayItemConfig] = Decoder.forProduct2("name", "command")(TrayItemConfig.apply)
}

// TODO: Make this an ADT with special configs for each case
final case class GlobalAction(id: GlobalActionId, shortcut: KeyboardShortcut)

object GlobalAction {

  implicit val decoder: Decoder[GlobalAction] = Decoder.forProduct2("id", "shortcut")(GlobalAction.apply)
}

sealed trait GlobalActionId extends EnumEntry with LowerCamelcase

object GlobalActionId extends Enum[GlobalActionId] with CirceEnum[GlobalActionId] {
  case object MinimizeWindow extends GlobalActionId
  case object MaximizeWindow extends GlobalActionId
  case object ToggleMaximizeWindow extends GlobalActionId
  case object CenterWindow extends GlobalActionId
  case object MoveToNextScreen extends GlobalActionId
  case object MoveToPreviousScreen extends GlobalActionId
  case object ResizeToScreenSize extends GlobalActionId
  case object ResizeFullHeightMaintainAspectRatio extends GlobalActionId
  case object CycleWindowSizeLeft extends GlobalActionId
  case object CycleWindowSizeRight extends GlobalActionId
  case object CycleWindowSizeTop extends GlobalActionId
  case object CycleWindowSizeBottom extends GlobalActionId

  lazy val values: IndexedSeq[GlobalActionId] = findValues
}
