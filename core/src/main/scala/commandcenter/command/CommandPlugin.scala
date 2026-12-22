package commandcenter.command

import com.typesafe.config.Config
import commandcenter.config.ConfigParserExtensions
import commandcenter.event.KeyboardShortcut
import commandcenter.util.OS
import commandcenter.CCRuntime.Env
import zio.*

trait CommandPlugin[A <: Command[?]] extends ConfigParserExtensions {
  def make(config: Config): RIO[Scope & Env, A]

  def commandNames(config: Config, default: String*): IO[CommandPluginError, List[String]] =
    config.getZIO("commandNames", default.toList)

  def shortcuts(config: Config): IO[CommandPluginError, Set[KeyboardShortcut]] =
    config.getZIO("shortcuts", Set.empty[KeyboardShortcut])
}

object CommandPlugin {

  private val loadParallelism: Int = 8

  def loadAll(
      config: Config,
      path: String
  ): ZIO[Scope & Env, CommandPluginError.UnexpectedException, List[Command[?]]] = {
    import scala.jdk.CollectionConverters.*

    for {
      commandConfigs <-
        ZIO
          .attempt(config.getConfigList(path).asScala.toList)
          .mapError(CommandPluginError.UnexpectedException.apply)
      commands <- ZIO
                    .foreachPar(commandConfigs) { c =>
                      Command
                        .parse(c)
                        .asSome
                        .catchAll {
                          case CommandPluginError.PluginNotApplicable(commandType, reason) =>
                            ZIO
                              .logDebug(
                                s"Skipping loading `$commandType` plugin because it's not applicable: $reason"
                              )
                              .as(None)

                          case CommandPluginError.PluginNotFound(typeName, _) =>
                            ZIO.logWarning(s"Plugin '$typeName' not found").as(None)

                          case CommandPluginError.PluginsNotSupported(typeName) =>
                            ZIO
                              .logWarning(
                                s"Cannot load `$typeName` because external plugins not yet supported for Substrate VM."
                              )
                              .as(None)

                          case error: CommandPluginError.UnexpectedException =>
                            for {
                              typeName <- ZIO.attempt(c.getString("type")).orElseSucceed("<unknown>")
                              _        <- ZIO.logWarningCause(
                                     s"Skipping loading `$typeName` plugin because it failed to load",
                                     Cause.fail(error.cause)
                                   )
                            } yield None
                        }
                    }
                    .withParallelism(loadParallelism)
    } yield commands.flatten.filter(c => c.supportedOS.isEmpty || c.supportedOS.contains(OS.os))
  }

  def loadDynamically(c: Config, typeName: String): ZIO[Scope & Env, CommandPluginError, Command[Any]] = {
    // Plugins are Scala objects, whose class names end with `$`. It's optional in the config.
    val objectClassName = typeName.stripSuffix("$") + "$"

    for {
      pluginClass <- ZIO
                       .attempt(Class.forName(objectClassName))
                       .mapError {
                         case e: ClassNotFoundException => CommandPluginError.PluginNotFound(typeName, e)
                         case other                     => CommandPluginError.UnexpectedException(other)
                       }
      plugin <- ZIO
                  .attempt(
                    pluginClass.getField("MODULE$").get(null).asInstanceOf[CommandPlugin[Command[?]]]
                  )
                  .mapError(CommandPluginError.UnexpectedException.apply)
      command <- plugin.make(c).mapError(CommandPluginError.fromThrowable)
    } yield command
  }
}

sealed abstract class CommandPluginError(cause: Throwable) extends Exception(cause) with Product with Serializable

object CommandPluginError {
  final case class PluginNotApplicable(commandType: CommandType, reason: String) extends CommandPluginError(null)
  final case class PluginNotFound(typeName: String, cause: Throwable) extends CommandPluginError(cause)
  final case class PluginsNotSupported(typeName: String) extends CommandPluginError(null)
  final case class UnexpectedException(cause: Throwable) extends CommandPluginError(cause)

  def fromThrowable(t: Throwable): CommandPluginError = t match {
    case e: CommandPluginError => e
    case other                 => UnexpectedException(other)
  }
}
