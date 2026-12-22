package commandcenter

import com.typesafe.config.ConfigFactory
import commandcenter.config.ConfigParserExtensions.*
import commandcenter.CCRuntime.Env
import zio.*
import zio.test.*

object CCConfigSpec extends CommandBaseSpec {

  def loadTray(tray: String): RIO[Env, TrayConfig] =
    ZIO.scoped {
      CCConfig
        .loadFrom(
          ConfigFactory.parseString(
            s"""commands: []
               |aliases: {}
               |general: {debounceDelay: 150ms}
               |display: {width: 0, maxHeight: 0, opacity: 1.0, fonts: []}
               |keyboard: {openShortcut: "control space"}
               |globalActions: []
               |$tray
               |""".stripMargin
          )
        )
        .map(_.tray)
    }

  def spec: Spec[TestEnvironment & Env, Any] =
    suite("CCConfigSpec")(
      test("font styles are optional, and unknown ones are an error") {
        def font(style: String) = ConfigFactory.parseString(s"{name: Menlo, size: 12 $style}").as[FontConfig]

        assertTrue(
          font("") == Right(FontConfig("Menlo", 12, bold = false, italic = false)),
          font(", style: Bold Italic") == Right(FontConfig("Menlo", 12, bold = true, italic = true)),
          font(", style: wavy").left.exists(_.getMessage.contains("Unknown font style: wavy"))
        )
      },
      test("a missing section is reported by name") {
        ZIO
          .scoped[Env](CCConfig.loadFrom(ConfigFactory.parseString("commands: [], aliases: {}")))
          .flip
          .map(error => assertTrue(error.getMessage.contains("Path not found in config: general")))
      },
      suite("tray")(
        test("is enabled without any items by default, so that older configs keep working") {
          for {
            missing <- loadTray("")
            empty   <- loadTray("tray: {}")
          } yield assertTrue(missing == TrayConfig(enabled = true, Vector.empty), empty == missing)
        },
        test("keeps the items in order") {
          for {
            tray <- loadTray(
                      """tray: {
                        |  items: [
                        |    {name: "Screensaver", command: "system screensaver --delay 0"}
                        |    {name: "Reload", command: "reload"}
                        |  ]
                        |}""".stripMargin
                    )
          } yield assertTrue(
            tray.items == Vector(
              TrayItemConfig("Screensaver", "system screensaver --delay 0"),
              TrayItemConfig("Reload", "reload")
            )
          )
        },
        test("can be disabled") {
          for {
            tray <- loadTray("tray: {enabled: false}")
          } yield assertTrue(!tray.enabled)
        },
        test("an item without a command is an error") {
          for {
            exit <- loadTray("""tray: {items: [{name: "Screensaver"}]}""").exit
          } yield assertTrue(exit.isFailure)
        }
      )
    )
}
