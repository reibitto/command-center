package commandcenter.command

import com.typesafe.config.ConfigFactory
import commandcenter.{CommandBaseSpec, Conf, ConfigLive, Timers}
import commandcenter.tools.Tools
import commandcenter.view.Rendered
import commandcenter.CCRuntime.Env
import zio.*
import zio.test.*

import java.io.{File, InputStream}
import java.nio.file.Files

object TimerCommandSpec extends CommandBaseSpec {

  final case class RecordingTools(notifications: Ref[Chunk[String]], notifyTime: Duration) extends Tools {
    def hide: Task[Unit] = ZIO.unit
    def getClipboard: Task[String] = ZIO.succeed("")
    def setClipboard(text: String): Task[Unit] = ZIO.unit
    def beep: Task[Unit] = ZIO.unit
    def playSound(inputStream: InputStream): Task[Unit] = ZIO.unit
    def notify(message: String, title: String): Task[Unit] = ZIO.sleep(notifyTime) *> notifications.update(_ :+ message)
  }

  final case class Fixture(command: UIO[TimerCommand], tools: RecordingTools, timers: Timers) {

    def preview(input: String): URIO[Env, PreviewResult[Unit]] =
      command
        .flatMap(c => Command.search(Vector(c), Map.empty, input, defaultCommandContext))
        .map(_.previews.head)
        .provideSomeEnvironment[Env](_.add[Timers](timers))

    def run(preview: PreviewResult[Unit]): RIO[Env, Unit] =
      preview.onRun.provideSomeEnvironment[Env](_.add[Tools](tools).add[Timers](timers))

    def run(input: String): RIO[Env, Unit] = preview(input).flatMap(run(_))

    def text(input: String): URIO[Env, String] =
      preview(input).map(_.renderFn().asInstanceOf[Rendered.Ansi].ansiStr.plainText)

    def notified: UIO[Chunk[String]] = tools.notifications.get

    def active: UIO[Vector[String]] = timers.active.map(_.map(_.label))
  }

  def makeFixture(command: UIO[TimerCommand], notifyTime: Duration = Duration.Zero): UIO[Fixture] =
    for {
      notifications <- Ref.make(Chunk.empty[String])
      timers        <- Timers.make
    } yield Fixture(command, RecordingTools(notifications, notifyTime), timers)

  val fixture: IO[CommandPluginError, Fixture] =
    TimerCommand.make(ConfigFactory.empty).flatMap(c => makeFixture(ZIO.succeed(c)))

  final case class ReloadFixture(timer: Fixture, conf: ConfigLive, configFile: File) {

    def writeConfig(contents: String): Task[Unit] =
      ZIO.attemptBlocking(Files.writeString(configFile.toPath, contents)).unit

    def reload: RIO[Env, Unit] = conf.reload.provideSomeEnvironment[Env](_.add[Conf](conf)).unit
  }

  def config(timerCommandName: String): String =
    s"""commands: [{type: "TimerCommand", commandNames: ["$timerCommandName"]}]
       |aliases: {}
       |general: {debounceDelay: 150ms}
       |display: {width: 0, maxHeight: 0, opacity: 1.0, fonts: []}
       |keyboard: {openShortcut: "control space"}
       |globalActions: []
       |""".stripMargin

  // Goes through the real config loading, with the command always taken from the currently loaded config
  val reloadFixture: ZIO[Scope & Env, Throwable, ReloadFixture] =
    for {
      file <- ZIO.acquireRelease(ZIO.attemptBlocking(File.createTempFile("command-center", ".conf")))(f =>
                ZIO.attemptBlocking(f.delete()).ignore
              )
      conf  <- ConfigLive.layer.build.map(_.get)
      timer <- makeFixture(conf.config.map(_.commands.collectFirst { case c: TimerCommand => c }.get))
      f = ReloadFixture(timer, conf, file)
      _ <- f.writeConfig(config("timer"))
      _ <- TestSystem.putEnv("COMMAND_CENTER_CONFIG_PATH", file.getAbsolutePath)
      _ <- conf.load
    } yield f

  def spec: Spec[TestEnvironment & Env, Any] =
    suite("TimerCommandSpec")(
      suite("start")(
        test("without a message, notifies with the default text once the duration has passed") {
          for {
            f      <- fixture
            _      <- f.run("timer 15m")
            _      <- TestClock.adjust(14.minutes)
            before <- f.notified
            _      <- TestClock.adjust(1.minute)
            after  <- f.notified
            active <- f.active
          } yield assertTrue(before.isEmpty, after == Chunk("Timer completed after 15 m"), active.isEmpty)
        },
        test("takes the message with or without the flag") {
          for {
            f        <- fixture
            _        <- f.run("timer 1m Call Sally")
            _        <- f.run("""timer 2m -m "Call Bob"""")
            _        <- f.run("""timer -m "Call Eve" 3m""")
            _        <- TestClock.adjust(3.minutes)
            notified <- f.notified
          } yield assertTrue(notified == Chunk("Call Sally", "Call Bob", "Call Eve"))
        },
        test("a subcommand name after the duration is a message") {
          for {
            f      <- fixture
            _      <- f.run("timer 1m delete")
            active <- f.active
          } yield assertTrue(active == Vector("delete"))
        },
        test("multiple timers in one line all start right away") {
          for {
            f        <- fixture
            _        <- f.run("timer 1m first; timer 1m second")
            _        <- TestClock.adjust(1.minute)
            notified <- f.notified
          } yield assertTrue(notified.toSet == Set("first", "second"))
        }
      ),
      suite("list")(
        test("shows active timers by index, soonest to finish first") {
          for {
            f    <- fixture
            _    <- f.run("timer 20m later")
            _    <- f.run("timer 5m")
            _    <- TestClock.adjust(1500.millis)
            text <- f.text("timer")
          } yield assertTrue(text.endsWith("\nActive timers:\n[0] 5 m timer in 4 m 59 s\n[1] later in 19 m 59 s"))
        },
        test("shows only the usage without any timers") {
          for {
            f    <- fixture
            text <- f.text("timer")
          } yield assertTrue(text.contains("Usage:"), !text.contains("Active timers"))
        }
      ),
      suite("update")(
        test("restarts the first timer with the new duration and keeps its message") {
          for {
            f      <- fixture
            _      <- f.run("timer 10m tea")
            _      <- TestClock.adjust(9.minutes)
            _      <- f.run("timer update 5m")
            _      <- TestClock.adjust(4.minutes)
            before <- f.notified
            _      <- TestClock.adjust(1.minute)
            after  <- f.notified
          } yield assertTrue(before.isEmpty, after == Chunk("tea"))
        },
        test("the default text follows the new duration") {
          for {
            f        <- fixture
            _        <- f.run("timer 10m")
            _        <- f.run("timer update 5m")
            _        <- TestClock.adjust(10.minutes)
            notified <- f.notified
          } yield assertTrue(notified == Chunk("Timer completed after 5 m"))
        },
        test("changing only the message keeps the finish time") {
          for {
            f        <- fixture
            _        <- f.run("timer 10m tea")
            _        <- TestClock.adjust(6.minutes)
            _        <- f.run("timer update -m coffee")
            _        <- TestClock.adjust(4.minutes)
            notified <- f.notified
          } yield assertTrue(notified == Chunk("coffee"))
        },
        test("takes an index, a duration and a message together") {
          for {
            f      <- fixture
            _      <- f.run("timer 1m first")
            _      <- f.run("timer 2m second")
            _      <- f.run("timer update -i 1 30s third one")
            active <- f.active
          } yield assertTrue(active == Vector("third one", "first"))
        },
        test("previews the timer before and after") {
          for {
            f        <- fixture
            _        <- f.run("timer 10m")
            duration <- f.text("timer update 5m")
            message  <- f.text("timer update -m tea")
          } yield assertTrue(
            duration == "Timer Update 10 m timer in 10 m → 5 m timer in 5 m",
            message == "Timer Update 10 m timer in 10 m → tea in 10 m"
          )
        },
        test("a mistyped duration is an error and changes nothing") {
          for {
            f      <- fixture
            _      <- f.run("timer 1m tea")
            text   <- f.text("timer update 20x")
            _      <- f.run("timer update 20x")
            active <- f.active
          } yield assertTrue(text.contains("Invalid Duration: 20x"), active == Vector("tea"))
        },
        test("does nothing if the timer finished after it was previewed") {
          for {
            f        <- fixture
            _        <- f.run("timer 1m tea")
            preview  <- f.preview("timer update 5m")
            _        <- TestClock.adjust(1.minute)
            _        <- f.run(preview)
            _        <- TestClock.adjust(5.minutes)
            notified <- f.notified
          } yield assertTrue(notified == Chunk("tea"))
        }
      ),
      suite("delete")(
        test("deletes the first timer by default, which then never notifies") {
          for {
            f        <- fixture
            _        <- f.run("timer 2m second")
            _        <- f.run("timer 1m first")
            _        <- f.run("timer delete")
            _        <- TestClock.adjust(2.minutes)
            notified <- f.notified
          } yield assertTrue(notified == Chunk("second"))
        },
        test("takes an index with or without the flag") {
          for {
            f       <- fixture
            _       <- ZIO.foreachDiscard(List("1m a", "2m b", "3m c"))(args => f.run(s"timer $args"))
            _       <- f.run("timer delete 1")
            active1 <- f.active
            _       <- f.run("timer delete -i 1")
            active2 <- f.active
          } yield assertTrue(active1 == Vector("a", "c"), active2 == Vector("a"))
        },
        test("an unknown index is an error and deletes nothing") {
          for {
            f      <- fixture
            none   <- f.text("timer delete")
            _      <- f.run("timer 1m tea")
            text   <- f.text("timer delete 3")
            _      <- f.run("timer delete 3")
            active <- f.active
          } yield assertTrue(
            none.contains("No active timers"),
            text.contains("No timer at index 3"),
            active == Vector("tea")
          )
        }
      ),
      test("clear deletes every timer") {
        for {
          f        <- fixture
          _        <- f.run("timer 1m a")
          _        <- f.run("timer 2m b")
          _        <- f.run("timer clear")
          active   <- f.active
          _        <- TestClock.adjust(2.minutes)
          notified <- f.notified
        } yield assertTrue(active.isEmpty, notified.isEmpty)
      },
      test("a timer that is already notifying can't be changed, and notifies once") {
        for {
          command  <- TimerCommand.make(ConfigFactory.empty)
          f        <- makeFixture(ZIO.succeed(command), notifyTime = 3.seconds)
          _        <- f.run("timer 1m tea")
          preview  <- f.preview("timer update 5m")
          _        <- TestClock.adjust(1.minute)
          active   <- f.active
          _        <- f.run(preview)
          _        <- TestClock.adjust(10.minutes)
          notified <- f.notified
        } yield assertTrue(active.isEmpty, notified == Chunk("tea"))
      },
      suite("config reload")(
        test("keeps timers listed, and each still notifies once") {
          for {
            f        <- reloadFixture
            _        <- f.timer.run("timer 10m tea")
            before   <- f.timer.command
            _        <- TestClock.adjust(4.minutes)
            _        <- f.reload *> f.reload
            after    <- f.timer.command
            text     <- f.timer.text("timer")
            _        <- TestClock.adjust(6.minutes)
            notified <- f.timer.notified
            active   <- f.timer.active
          } yield assertTrue(
            before ne after,
            text.endsWith("\nActive timers:\n[0] tea in 6 m"),
            notified == Chunk("tea"),
            active.isEmpty
          )
        },
        test("timers from before can be updated and deleted, also under a new command name") {
          for {
            f        <- reloadFixture
            _        <- f.timer.run("timer 1m a")
            _        <- f.timer.run("timer 2m b")
            _        <- f.writeConfig(config("countdown"))
            _        <- f.reload
            _        <- f.timer.run("countdown update -i 1 5m c")
            _        <- f.timer.run("countdown delete")
            active   <- f.timer.active
            _        <- TestClock.adjust(5.minutes)
            notified <- f.timer.notified
          } yield assertTrue(active == Vector("c"), notified == Chunk("c"))
        },
        test("a preview from before the reload still acts on its timer") {
          for {
            f       <- reloadFixture
            _       <- f.timer.run("timer 1m tea")
            preview <- f.timer.preview("timer delete")
            _       <- f.reload
            _       <- f.timer.run(preview)
            active  <- f.timer.active
          } yield assertTrue(active.isEmpty)
        },
        test("a broken config keeps the timers") {
          for {
            f      <- reloadFixture
            _      <- f.timer.run("timer 1m tea")
            _      <- f.writeConfig("commands: [")
            reload <- f.reload.exit
            text   <- f.timer.text("timer")
          } yield assertTrue(reload.isFailure, text.endsWith("\nActive timers:\n[0] tea in 1 m"))
        }
        // Loading a config skips commands that the current OS doesn't support
      ).provideSomeLayer[TestEnvironment & Env](Scope.default) @@ TestAspect.os(os => os.isMac || os.isWindows)
    ) @@ useTestClock
}
