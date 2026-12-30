package commandcenter.util

import commandcenter.{CommandBaseSpec, Sttp}
import commandcenter.CCRuntime.Env
import sttp.capabilities.zio.ZioStreams
import sttp.client3.{Identity, RequestT, Response}
import sttp.model.StatusCode
import zio.*
import zio.test.*

import java.time.Instant

object ServerStatusSpec extends CommandBaseSpec {

  /** Counts the requests and answers them with `respond`. */
  final private class FakeServer(count: Ref[Int], respond: Ref[Task[StatusCode]]) extends Sttp {

    def send[T](request: RequestT[Identity, T, ZioStreams]): Task[Response[T]] =
      count.update(_ + 1) *> respond.get.flatten.map(code => Response(().asInstanceOf[T], code))

    val requests: UIO[Int] = count.get
    val up: UIO[Unit] = answer(StatusCode.Ok)
    val down: UIO[Unit] = respond.set(ZIO.fail(new Exception("Connection refused")))
    val stuck: UIO[Unit] = respond.set(ZIO.never)
    def answer(code: StatusCode): UIO[Unit] = respond.set(ZIO.succeed(code))
    def slow(delay: Duration): UIO[Unit] = respond.set(ZIO.succeed(StatusCode.Ok).delay(delay))

    def ask(status: ServerStatus): UIO[Boolean] = status.isUp.provideEnvironment(ZEnvironment[Sttp](this))
  }

  private def make: UIO[(FakeServer, ServerStatus)] =
    for {
      // In the middle of the day in any time zone the tests are likely to run in
      _       <- TestClock.setTime(Instant.parse("2026-01-01T03:00:00Z"))
      count   <- Ref.make(0)
      respond <- Ref.make[Task[StatusCode]](ZIO.succeed(StatusCode.Ok))
      status  <- ServerStatus.make("http://localhost:1")
    } yield (new FakeServer(count, respond), status)

  def spec: Spec[TestEnvironment & Env, Any] =
    suite("ServerStatusSpec")(
      test("asks once while the server is up, until the next day") {
        for {
          (server, status) <- make
          first            <- server.ask(status)
          _                <- server.down
          _                <- TestClock.adjust(1.hour)
          sameDay          <- server.ask(status).repeatN(20)
          requests         <- server.requests
          _                <- TestClock.adjust(24.hours)
          nextDay          <- server.ask(status)
        } yield assertTrue(first, sameDay, requests == 1, !nextDay)
      },
      test("asks again after a while when the server was down") {
        for {
          (server, status) <- make
          _                <- server.down
          first            <- server.ask(status)
          _                <- server.up
          soon             <- server.ask(status)
          requests         <- server.requests
          _                <- TestClock.adjust(1.minute)
          later            <- server.ask(status)
        } yield assertTrue(!first, !soon, requests == 1, later)
      },
      test("a refusal still means that the server is up, an error of its own doesn't") {
        for {
          (server, refusing) <- make
          _                  <- server.answer(StatusCode.Forbidden)
          refused            <- server.ask(refusing)
          (server, failing)  <- make
          _                  <- server.answer(StatusCode.BadGateway)
          failed             <- server.ask(failing)
        } yield assertTrue(refused, !failed)
      },
      test("gives up on a server that never answers") {
        for {
          (server, status) <- make
          _                <- server.stuck
          asking           <- server.ask(status).fork
          _                <- TestClock.adjust(1.second)
          stuck            <- asking.join
        } yield assertTrue(!stuck)
      },
      test("an interrupted search doesn't start the request over") {
        for {
          (server, status) <- make
          _                <- server.slow(500.millis)
          asking           <- server.ask(status).fork
          _                <- server.requests.repeatUntil(_ == 1)
          _                <- asking.interrupt
          again            <- server.ask(status).fork
          _                <- TestClock.adjust(500.millis)
          isUp             <- again.join
          requests         <- server.requests
        } yield assertTrue(isUp, requests == 1)
      }
    ) @@ useTestClock
}
