package commandcenter.util

import zio.process.Command
import zio.test.*
import zio.Scope

object ScriptProcessSpec extends ZIOSpecDefault {

  def spec: Spec[TestEnvironment & Scope, Any] =
    suite("ScriptProcessSpec")(
      test("returns the output of a successful script") {
        ScriptProcess.run(Command("sh", "-c", "echo hello")).map(output => assertTrue(output.trim == "hello"))
      },
      test("fails with the error output when the exit code isn't 0") {
        ScriptProcess
          .run(Command("sh", "-c", "echo partial; echo broken >&2; exit 3"))
          .flip
          .map(error => assertTrue(error == ScriptError(3, "broken")))
      }
    ) @@ TestAspect.os(!_.isWindows)
}
