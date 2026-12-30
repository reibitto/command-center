package commandcenter.util

import commandcenter.util.ServerStatus.Check
import commandcenter.Sttp
import sttp.client3.{basicRequest, ignore, UriContext}
import zio.*

import java.time.OffsetDateTime

/** Whether a site answers, such as a self-hosted app. The answer is remembered,
  * so that asking on every keystroke is cheap: a site that was up is taken to
  * be up for the rest of the day, and one that wasn't is asked again after
  * `retryAfter`.
  */
final case class ServerStatus(
    url: String,
    timeout: Duration,
    retryAfter: Duration,
    lastCheck: Ref.Synchronized[Option[Check]]
) {

  def isUp: URIO[Sttp, Boolean] =
    for {
      now   <- Clock.currentDateTime
      known <- lastCheck.get.map(_.filter(isRecent(_, now)))
      isUp  <- known match {
                case Some(check) => ZIO.succeed(check.isUp)
                // A daemon, since typing on interrupts the search but shouldn't start the request over
                case None => refresh(now).forkDaemon.flatMap(_.join)
              }
    } yield isUp

  private def refresh(now: OffsetDateTime): URIO[Sttp, Boolean] =
    lastCheck.modifyZIO {
      case known @ Some(check) if isRecent(check, now) => ZIO.succeed(check.isUp -> known)
      case _                                           => request.map(isUp => isUp -> Some(Check(now, isUp)))
    }

  private def isRecent(check: Check, now: OffsetDateTime): Boolean =
    if (check.isUp) check.time.toLocalDate == now.toLocalDate
    else now.isBefore(check.time.plus(retryAfter))

  private def request: URIO[Sttp, Boolean] =
    Sttp
      .send(basicRequest.get(uri"$url").response(ignore))
      .timeoutFail(new Exception(s"Request timed out after ${timeout.render}"))(timeout)
      // Some sites refuse requests that don't come from a browser, but they are up
      .map(!_.code.isServerError)
      .catchAllCause(c => ZIO.logDebug(s"$url is unavailable: ${c.squash.getMessage}").as(false))
}

object ServerStatus {
  final case class Check(time: OffsetDateTime, isUp: Boolean)

  def make(url: String, timeout: Duration = 1.second, retryAfter: Duration = 1.minute): UIO[ServerStatus] =
    Ref.Synchronized.make(Option.empty[Check]).map(ServerStatus(url, timeout, retryAfter, _))
}
