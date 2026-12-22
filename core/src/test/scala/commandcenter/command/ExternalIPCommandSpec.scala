package commandcenter.command

import commandcenter.CCRuntime.Env
import commandcenter.CommandBaseSpec
import zio.test.*

object ExternalIPCommandSpec extends CommandBaseSpec {

  def spec: Spec[TestEnvironment & Env, Any] =
    suite("ExternalIPCommandSpec")(
      test("a single letter doesn't start a network lookup") {
        val command = ExternalIPCommand(List("externalip"))

        for {
          result <- command.preview(SearchInput("e", List("e"), command.commandNames, defaultCommandContext)).either
        } yield assertTrue(result == Left(CommandError.NotApplicable))
      }
    )
}
