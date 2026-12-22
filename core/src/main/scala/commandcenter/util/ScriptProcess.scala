package commandcenter.util

import zio.*
import zio.process.Command

final case class ScriptError(exitCode: Int, details: String)
    extends Exception(s"Script failed with exit code $exitCode: $details")

private[util] object ScriptProcess {

  // `Command#string` alone ignores the exit code, so a failing script would look like it succeeded
  def run(command: Command): Task[String] =
    for {
      process          <- command.run
      (output, errors) <- process.stdout.string <&> process.stderr.string
      exitCode         <- process.exitCode
      _                <- ZIO.fail(ScriptError(exitCode.code, errors.trim)).when(exitCode != ExitCode.success)
    } yield output
}
