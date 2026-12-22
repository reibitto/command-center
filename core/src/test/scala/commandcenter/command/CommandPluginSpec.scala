package commandcenter.command

import com.typesafe.config.ConfigFactory
import commandcenter.CCRuntime.Env
import commandcenter.CommandBaseSpec
import zio.test.*
import zio.ZIO

object CommandPluginSpec extends CommandBaseSpec {

  private def load(typeName: String) = ZIO.scoped[Env](CommandPlugin.loadDynamically(ConfigFactory.empty, typeName))

  def spec: Spec[TestEnvironment & Env, Any] =
    suite("CommandPluginSpec")(
      test("loads a plugin by its object class name") {
        load("commandcenter.command.UUIDCommand$").map(c => assertTrue(c.commandType == CommandType.UUIDCommand))
      },
      test("the trailing `$` is optional") {
        load("commandcenter.command.UUIDCommand").map(c => assertTrue(c.commandType == CommandType.UUIDCommand))
      },
      test("an unknown plugin is reported as not found") {
        load("commandcenter.command.Missing$").flip.map { error =>
          assertTrue(
            error.is(_.subtype[CommandPluginError.PluginNotFound]).typeName == "commandcenter.command.Missing$"
          )
        }
      }
    )
}
