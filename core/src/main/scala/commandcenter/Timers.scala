package commandcenter

import commandcenter.tools.Tools
import zio.*

import java.time.temporal.ChronoUnit
import java.time.Instant

final case class ActiveTimer(
    message: Option[String],
    duration: Duration,
    runsAt: Instant,
    cancelled: Promise[Nothing, Unit]
) {
  def label: String = ActiveTimer.label(message, duration)

  def doneMessage: String = message.getOrElse(s"Timer completed after ${duration.render}")

  // Rounded up to whole seconds, since the milliseconds are only noise to a reader
  def remaining(now: Instant): Duration =
    Duration.fromInterval(now, runsAt).max(Duration.Zero).plusMillis(999).truncatedTo(ChronoUnit.SECONDS)
}

object ActiveTimer {

  def label(message: Option[String], duration: Duration): String =
    message.getOrElse(s"${duration.render} timer")
}

// Kept in the app's environment instead of `TimerCommand`, because reloading the config recreates every command
final case class Timers(activeRef: Ref[Vector[ActiveTimer]]) {

  // Sorted by soonest to finish
  def active: UIO[Vector[ActiveTimer]] = activeRef.get

  // Waits in the background so that commands after this one in a `;` statement aren't held up until the timer is done
  def start(message: Option[String], duration: Duration, runsAt: Instant): URIO[Tools, Unit] =
    for {
      cancelled <- Promise.make[Nothing, Unit]
      now       <- Clock.instant
      timer = ActiveTimer(message, duration, runsAt, cancelled)
      _ <- activeRef.update(timers => (timers :+ timer).sortBy(_.runsAt))
      // Removed before notifying, so a timer that is going off can't be updated or deleted halfway through
      // Note: Can't use JOptionPane here for message dialogs until Graal native-image supports Swing
      _ <- (cancelled.await.timeout(Duration.fromInterval(now, runsAt)) *>
             Tools.notify(timer.doneMessage, "Command Center Timer Event").whenZIO(remove(timer))).forkDaemon
    } yield ()

  // Returns false if the timer already finished or was cancelled
  def cancel(timer: ActiveTimer): UIO[Boolean] =
    remove(timer) <* timer.cancelled.succeed(())

  private def remove(timer: ActiveTimer): UIO[Boolean] =
    activeRef.modify(timers => (timers.contains(timer), timers.filterNot(_ == timer)))
}

object Timers {
  def active: URIO[Timers, Vector[ActiveTimer]] = ZIO.serviceWithZIO[Timers](_.active)

  def start(message: Option[String], duration: Duration, runsAt: Instant): URIO[Timers & Tools, Unit] =
    ZIO.serviceWithZIO[Timers](_.start(message, duration, runsAt))

  def cancel(timer: ActiveTimer): URIO[Timers, Boolean] = ZIO.serviceWithZIO[Timers](_.cancel(timer))

  def make: UIO[Timers] = Ref.make(Vector.empty[ActiveTimer]).map(Timers(_))

  def layer: ULayer[Timers] = ZLayer(make)
}
