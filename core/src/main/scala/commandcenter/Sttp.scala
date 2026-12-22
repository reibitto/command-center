package commandcenter

import sttp.capabilities.zio.ZioStreams
import sttp.client3.{Identity, RequestT, Response, SttpBackend}
import sttp.client3.httpclient.zio.HttpClientZioBackend
import zio.*

trait Sttp {
  def send[T](request: RequestT[Identity, T, ZioStreams]): Task[Response[T]]
}

object Sttp {

  def send[T](request: RequestT[Identity, T, ZioStreams]): ZIO[Sttp, Throwable, Response[T]] =
    ZIO.serviceWithZIO[Sttp](_.send(request))
}

final case class SttpLive(backend: Task[SttpBackend[Task, ZioStreams]]) extends Sttp {

  def send[T](request: RequestT[Identity, T, ZioStreams]): Task[Response[T]] =
    backend.flatMap(request.send(_))
}

object SttpLive {

  def make: ZLayer[Any, Throwable, Sttp] =
    // In the background, since setting up TLS is slow and nothing needs it during startup
    ZLayer.scoped(HttpClientZioBackend.scoped().forkScoped.map(fiber => SttpLive(fiber.join)))

}
