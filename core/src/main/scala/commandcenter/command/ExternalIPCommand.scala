package commandcenter.command

import com.typesafe.config.Config
import commandcenter.tools.Tools
import commandcenter.util.OS
import commandcenter.view.Renderer
import commandcenter.CCRuntime.Env
import fansi.Color
import zio.*
import zio.process.Command as PCommand

final case class ExternalIPCommand(commandNames: List[String]) extends Command[String] {
  val commandType: CommandType = CommandType.ExternalIPCommand
  val title: String = "External IP"

  def preview(searchInput: SearchInput): ZIO[Env, CommandError, PreviewResults[String]] =
    for {
      // Single letters match by accident, and all other results would have to wait for this lookup
      input      <- searchInput.keyword.filterOrFail(_ => searchInput.input.length > 1)(CommandError.NotApplicable)
      externalIP <- getExternalIP
    } yield PreviewResults.one(
      Preview(externalIP)
        .score(Scores.veryHigh(input.context))
        .onRun(Tools.setClipboard(externalIP))
        .rendered(
          Renderer.renderDefault(title, Color.Magenta(externalIP))
        )
    )

  private def getExternalIP: ZIO[Any, CommandError, String] =
    OS.os match {
      case OS.Windows =>
        val prefix = "Address:"
        (for {
          lines <- PCommand("nslookup", "myip.opendns.com", "resolver1.opendns.com").lines
          ipOpt = lines.filter(_.startsWith("Address:")).drop(1).headOption.map { a =>
                    a.drop(prefix.length).trim
                  }
        } yield ipOpt)
          .mapError(CommandError.UnexpectedError(this))
          .someOrFail(CommandError.UnexpectedError.fromMessage(this)("Could not parse nslookup results"))

      case _ =>
        // By default an unreachable server takes 15 seconds to time out
        PCommand("dig", "+short", "+time=2", "+tries=1", "myip.opendns.com", "@resolver1.opendns.com").string
          .mapError(CommandError.UnexpectedError(this))
          .map(_.trim)
    }
}

object ExternalIPCommand extends CommandPlugin[ExternalIPCommand] {

  def make(config: Config): IO[CommandPluginError, ExternalIPCommand] =
    commandNames(config, "externalip").map(ExternalIPCommand(_))
}
