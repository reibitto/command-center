package commandcenter.command

import cats.syntax.apply.*
import com.monovore.decline
import com.monovore.decline.Opts
import com.typesafe.config.Config
import commandcenter.{ActiveTimer, Timers}
import commandcenter.command.CommonArgs.*
import commandcenter.command.TimerCommand.TimerSubcommand
import commandcenter.util.OS
import commandcenter.view.Renderer
import commandcenter.CCRuntime.Env
import fansi.{Color, Str}
import zio.*

import java.time.Instant

final case class TimerCommand(commandNames: List[String]) extends Command[Unit] {
  val commandType: CommandType = CommandType.TimerCommand
  val title: String = "Timer"

  val durationArg = Opts.argument[Duration]("duration")
  val messageFlag = Opts.option[String]("message", "Message to display when timer is done", "m")
  val messageOpt = messageFlag.orElse(Opts.arguments[String]("message").map(_.toList.mkString(" "))).orNone
  val indexFlag = Opts.option[Int]("index", "Index of the timer (0 is the next one to finish)", "i")

  val startOpts = (durationArg, messageOpt).mapN(TimerSubcommand.Start.apply)

  val updateCommand = decline.Command("update", "Change the duration and/or message of a timer") {
    // Without a duration the message needs the flag, otherwise a mistyped duration would silently rename the timer
    val changes = (durationArg.map(Option(_)), messageOpt).tupled
      .orElse(messageFlag.map(message => (Option.empty[Duration], Option(message))))

    (indexFlag.withDefault(0), changes).mapN { case (index, (duration, message)) =>
      TimerSubcommand.Update(index, duration, message)
    }
  }

  val deleteCommand = decline.Command("delete", "Delete a timer")(
    indexFlag.orElse(Opts.argument[Int]("index")).withDefault(0).map(TimerSubcommand.Delete.apply)
  )

  val clearCommand = decline.Command("clear", "Delete all timers")(Opts(TimerSubcommand.Clear))

  val timerCommand: decline.Command[TimerSubcommand] =
    decline.Command("timer", title)(startOpts.orElse(Opts.subcommands(updateCommand, deleteCommand, clearCommand)))

  // TODO: Support all OSes
  override val supportedOS: Set[OS] = Set(OS.MacOS, OS.Windows)

  def preview(searchInput: SearchInput): ZIO[Env, CommandError, PreviewResults[Unit]] =
    for {
      input  <- searchInput.args
      timers <- Timers.active
      now    <- Clock.instant
    } yield {
      val (message, run) = timerCommand
        .parse(input.args)
        .fold(
          help => (HelpMessage.formatted(help) ++ renderTimers(timers, now), ZIO.unit),
          previewSubcommand(_, timers, now)
        )

      PreviewResults.one(
        Preview.unit
          .onRun(run)
          .score(Scores.veryHigh(input.context))
          .rendered(Renderer.renderDefault(title, message))
      )
    }

  private def previewSubcommand(
      subcommand: TimerSubcommand,
      timers: Vector[ActiveTimer],
      now: Instant
  ): (Str, URIO[Env, Unit]) = {
    // Runs act on the previewed timer itself, since its index can shift if another timer finishes in the meantime
    def withTimer(index: Int)(f: ActiveTimer => (Str, URIO[Env, Unit])): (Str, URIO[Env, Unit]) =
      timers.lift(index) match {
        case Some(timer) =>
          val (message, run) = f(timer)
          (if (timers.length > 1) message ++ renderTimers(timers, now) else message, run)

        case None if timers.isEmpty => (Color.Red("No active timers"), ZIO.unit)
        case None                   => (Color.Red(s"No timer at index $index") ++ renderTimers(timers, now), ZIO.unit)
      }

    subcommand match {
      case TimerSubcommand.Start(duration, message) =>
        (
          Str(s"Reminder after ${duration.render}") ++ renderMessage(message),
          Clock.instant.flatMap(startedAt => Timers.start(message, duration, startedAt.plus(duration)))
        )

      case TimerSubcommand.Update(index, newDuration, newMessage) =>
        withTimer(index) { timer =>
          val message = newMessage.orElse(timer.message)
          val duration = newDuration.getOrElse(timer.duration)
          val remaining = newDuration.getOrElse(timer.remaining(now))

          val run = for {
            updatedAt <- Clock.instant
            wasActive <- Timers.cancel(timer)
            runsAt = newDuration.fold(timer.runsAt)(updatedAt.plus(_))
            _ <- Timers.start(message, duration, runsAt).when(wasActive)
          } yield ()

          val updated = renderTimer(ActiveTimer.label(message, duration), remaining)

          (Str("Update ") ++ renderTimer(timer, now) ++ " → " ++ updated, run)
        }

      case TimerSubcommand.Delete(index) =>
        withTimer(index)(timer => (Str("Delete ") ++ renderTimer(timer, now), Timers.cancel(timer).unit))

      case TimerSubcommand.Clear =>
        if (timers.isEmpty) (Color.Red("No active timers"), ZIO.unit)
        else
          (
            Str(s"Delete all timers (${timers.length})") ++ renderTimers(timers, now),
            Timers.active.flatMap(ZIO.foreachDiscard(_)(Timers.cancel))
          )
    }
  }

  private def renderMessage(message: Option[String]): Str =
    message.fold(Str(""))(m => Str(" for ") ++ Color.Magenta(m))

  private def renderTimer(timer: ActiveTimer, now: Instant): Str = renderTimer(timer.label, timer.remaining(now))

  private def renderTimer(label: String, remaining: Duration): Str =
    Color.Green(Str(label)) ++ s" in ${remaining.render}"

  private def renderTimers(timers: Vector[ActiveTimer], now: Instant): Str =
    if (timers.isEmpty) Str("")
    else
      Str("\nActive timers:") ++ Str.join(timers.zipWithIndex.map { case (timer, i) =>
        Str("\n") ++ Color.LightGray(s"[$i]") ++ " " ++ renderTimer(timer, now)
      })
}

object TimerCommand extends CommandPlugin[TimerCommand] {

  sealed trait TimerSubcommand

  object TimerSubcommand {
    final case class Start(duration: Duration, message: Option[String]) extends TimerSubcommand
    final case class Update(index: Int, duration: Option[Duration], message: Option[String]) extends TimerSubcommand
    final case class Delete(index: Int) extends TimerSubcommand
    case object Clear extends TimerSubcommand
  }

  def make(config: Config): IO[CommandPluginError, TimerCommand] =
    commandNames(config, "timer", "remind").map(TimerCommand(_))
}
