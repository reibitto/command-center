package commandcenter.command

import com.typesafe.config.ConfigFactory
import commandcenter.{CommandBaseSpec, Sttp}
import commandcenter.command.ChessCommand.ChessInterface.{ChessCom, Custom, Default, Lichess}
import commandcenter.CCRuntime.Env
import sttp.capabilities.zio.ZioStreams
import sttp.client3.{Identity, RequestT, Response}
import sttp.model.StatusCode
import zio.*
import zio.test.*

import java.net.URI

object ChessCommandSpec extends CommandBaseSpec {

  // Mirrors how Lichess decodes the PGN path segment.
  private def lichessPgn(uri: URI): String =
    uri.getPath.stripPrefix("/analysis/pgn/").replace('_', ' ')

  private def server(isUp: Boolean): Sttp = new Sttp {
    def send[T](request: RequestT[Identity, T, ZioStreams]): Task[Response[T]] =
      if (isUp) ZIO.succeed(Response(().asInstanceOf[T], StatusCode.Ok))
      else ZIO.fail(new Exception("Connection refused"))
  }

  /** The titles listed for "chess" while a custom site is up or down. */
  private def listed(isUp: Boolean)(configs: String*): RIO[Env, Set[String]] =
    for {
      commands <- ZIO.foreach(configs.toVector)(c =>
                    ChessCommand.make(ConfigFactory.parseString(s"""commandNames: ["chess"], $c"""))
                  )
      results <- Command
                   .search(commands, Map.empty, "chess", defaultCommandContext)
                   .provideSomeEnvironment[Env](_.add(server(isUp)))
    } yield results.previews.collect { case p: PreviewResult.Some[Unit] => p.source.title }.toSet

  def spec: Spec[TestEnvironment & Env, Any] =
    suite("ChessCommandSpec")(
      test("parse FEN") {
        assertTrue(
          ChessCommand.ChessState.Fen.parse("4k2r/6r1/8/8/8/8/3R4/R3K3").isDefined,
          ChessCommand.ChessState.Fen.parse("4k2r/6r1/8/8/8/8/3R4/R3K3 w").isDefined,
          ChessCommand.ChessState.Fen.parse("4k2r/6r1/8/8/8/8/3R4/R3K3 w Qk").isDefined,
          ChessCommand.ChessState.Fen.parse("4k2r/6r1/8/8/8/8/3R4/R3K3 w Qk -").isDefined,
          ChessCommand.ChessState.Fen.parse("4k2r/6r1/8/8/8/8/3R4/R3K3 w Qk - 0 1").isDefined
        )
      },
      test("compact a PGN") {
        val pgn = ChessCommand.ChessState.Pgn.parse(
          """|[Event "F/S Return Match"]
             |[Site "Belgrade, Serbia JUG"]
             |[Date "1992.11.04"]
             |[Round "29"]
             |[White "Fischer, Robert J."]
             |[Black "Spassky, Boris V."]
             |[Result "1/2-1/2"]
             |
             |1.e4 e5 2.Nf3 Nc6 3.Bb5 {This opening is called the Ruy Lopez.} 3...a6
             |4.Ba4 Nf6 5.O-O Be7 6.Re1 b5 7.Bb3 d6 8.c3 O-O 9.h3 Nb8 10.d4 Nbd7
             |11.c4 c6 12.cxb5 axb5 13.Nc3 Bb7 14.Bg5 b4 15.Nb1 h6 16.Bh4 c5 17.dxe5
             |Nxe4 18.Bxe7 Qxe7 19.exd6 Qf6 20.Nbd2 Nxd6 21.Nc4 Nxc4 22.Bxc4 Nb6
             |23.Ne5 Rae8 24.Bxf7+ Rxf7 25.Nxf7 Rxe1+ 26.Qxe1 Kxf7 27.Qe3 Qg5 28.Qxg5
             |hxg5 29.b3 Ke6 30.a3 Kd6 31.axb4 cxb4 32.Ra5 Nd5 33.f3 Bc8 34.Kf2 Bf5
             |35.Ra7 g6 36.Ra6+ Kc5 37.Ke1 Nf4 38.g3 Nxh3 39.Kd2 Kb5 40.Rd6 Kc5 41.Ra6
             |Nf2 42.g4 Bd3 43.Re6 1/2-1/2""".stripMargin
        )

        assertTrue(
          pgn.get.compact.startsWith("1.e4 e5 2.Nf3 Nc6 3.Bb5 3...a6 4.Ba4"),
          pgn.get.compact.endsWith("43.Re6 1/2-1/2")
        )
      },
      test("extract FEN from a PGN's [FEN] tag") {
        val pgn =
          """|[Event "Test"]
             |[SetUp "1"]
             |[FEN "rnbqkbnr/pppp1ppp/8/4p3/4P3/8/PPPP1PPP/RNBQKBNR w KQkq e6 0 2"]
             |
             |1.Nf3 Nc6""".stripMargin

        assertTrue(
          ChessCommand
            .extractFenFromPgn(pgn)
            .contains(
              "rnbqkbnr/pppp1ppp/8/4p3/4P3/8/PPPP1PPP/RNBQKBNR w KQkq e6 0 2"
            )
        )
      },
      test("compact a raw move list") {
        val pgn = ChessCommand.ChessState.Pgn.parse(
          """|1. e4 c6 2. d4 d6 3. Nc3 Nf6 4. f4 Qb6 5. Nf3 Bg4 6. Be2 Nbd7 7. e5 Nd5 8. O-O Nc3 9. bc3 e6
             |10. Ng5 Be2 11. Qe2 h6 12. Nf7 Kf7 13. f5 de5 14. fe6 Ke6 15. Rb1 Qb1 16. Qc4 Kd6 17. Ba3 Kc7
             |18. Rb1 Ba3 19. Qb3 Be7 20. Qb7 Kd6 21. de5 Ne5 22. Rd1 Ke6 23. Qb3 Kf5 24. Rf1 Ke4 25. Re1 Kf5
             |26. g4 Kf6 27. Rf1 Kg6 28. Qe6 Kh7 29. Qe5 Rhe8 30. Rf7 Bf8 31. Qf5 Kg8 32. Kf2 Bc5 33. Kg3 Re3
             |34. Kh4 Rae8 35. Rg7 Kg7 36. Qc5 R8e6 37. Qa7 Kg6 38. Qa8 Kf6 39. a4 Ke5 40. a5 Kd5 41. Qd8 Ke4
             |42. a6 Kf3 43. a7 Re2 44. Qd3 R6e3 45. Qe3""".stripMargin
        )

        assertTrue(
          pgn.get.compact.startsWith(
            "1. e4 c6 2. d4 d6 3. Nc3 Nf6 4. f4 Qb6 5. Nf3 Bg4 6. Be2 Nbd7 7. e5 Nd5 8. O-O Nc3 9. bc3 e6 10. Ng5"
          )
        )
      },
      test("Lichess URL drops comments and non-positional tags") {
        val pgn =
          """|[Event "Has {braces}; and a semicolon"]
             |[Result "1-0"]
             |
             |1. f4 { [%eval -0.10] } {[%emt 0:00:01]} Nc6 ; rest of line
             |2. Bd3?! { Why? #2 } (2. Nf3 Nf6) Bd7 $6 3. Qxf7+ 1-0""".stripMargin
        val uri = URI.create(Lichess.url(Lichess.parse(pgn)))

        assertTrue(
          lichessPgn(uri) == "1. f4 Nc6 2. Bd3?! (2. Nf3 Nf6) Bd7 $6 3. Qxf7+ 1-0",
          uri.getRawQuery == "color=white",
          uri.getRawFragment == null
        )
      },
      test("Lichess URL keeps the setup position") {
        val pgn =
          """|[Event "Puzzle"]
             |[SetUp "1"]
             |[FEN "rnbqkbnr/pppp1ppp/8/4p3/4P3/8/PPPP1PPP/RNBQKBNR w KQkq e6 0 2"]
             |[Black "player"]
             |
             |2. Nf3 Nc6 *""".stripMargin
        val uri = URI.create(Lichess.url(Lichess.parse(pgn)))

        assertTrue(
          lichessPgn(uri) ==
            """[SetUp "1"] [FEN "rnbqkbnr/pppp1ppp/8/4p3/4P3/8/PPPP1PPP/RNBQKBNR w KQkq e6 0 2"] 2. Nf3 Nc6 *""",
          uri.getRawQuery == "color=black"
        )
      },
      test("Lichess URL falls back to an empty board when the PGN can't fit") {
        val pgn = (1 to 600).map(n => s"$n. Nf3 Nf6").mkString(" ") + " *"

        assertTrue(Lichess.url(Lichess.parse(pgn)) == Lichess.analysisUrl)
      },
      test("a custom site gets the whole PGN or FEN") {
        val site = Custom(
          "http://chess.local/board",
          pgnUrlTemplate = Some("http://chess.local/board?pgn={query}&flip=true"),
          fenUrlTemplate = Some("http://chess.local/board#fen={query}")
        )
        val pgn =
          """|[White "A & B"]
             |[Result "1-0"]
             |
             |1. f4 {50% of games + more} e5 (1... d5) 2. fxe5 Qh4+ 1-0""".stripMargin
        val fen = "4k2r/6r1/8/8/8/8/3R4/R3K3 w Qk - 0 1"
        val pgnUri = URI.create(site.url(site.parse(pgn)))
        val fenUri = URI.create(site.url(site.parse(fen)))

        assertTrue(
          pgnUri.getQuery == s"pgn=$pgn&flip=true",
          pgnUri.getRawQuery.count(_ == '&') == 1,
          !pgnUri.getRawQuery.contains("+"),
          pgnUri.getRawFragment == null,
          fenUri.getFragment == s"fen=$fen",
          site.url(None) == site.siteUrl,
          site.copy(pgnUrlTemplate = None).url(site.parse(pgn)) == site.siteUrl
        )
      },
      test("the config names an interface or describes a custom one") {
        def parsed(config: String) = ChessCommand.make(ConfigFactory.parseString(config))

        for {
          plain  <- parsed("")
          named  <- parsed("""chessInterface: "chessCom"""")
          custom <- parsed(
                      """|chessInterface: {url: "http://chess.local", pgnUrlTemplate: "http://chess.local?pgn={query}"}
                         |fallback: "lichess"""".stripMargin
                    )
          unknown <- parsed("""chessInterface: "nothing"""").either
        } yield assertTrue(
          plain.chessInterface == Default,
          plain.siteStatus.isEmpty,
          named.chessInterface == ChessCom,
          custom.chessInterface == Custom("http://chess.local", Some("http://chess.local?pgn={query}"), None),
          custom.siteStatus.exists(_.url == "http://chess.local"),
          custom.fallback.contains(Lichess),
          unknown.isLeft
        )
      },
      test("a custom site is only listed while it's up or has a fallback") {
        val configs = List(
          """title: "lichess", chessInterface: "lichess"""",
          """title: "custom", chessInterface: {url: "http://chess.local"}""",
          """title: "with fallback", chessInterface: {url: "http://chess.local"}, fallback: "default""""
        )

        for {
          up   <- listed(isUp = true)(configs*)
          down <- listed(isUp = false)(configs*)
        } yield assertTrue(up == Set("lichess", "custom", "with fallback"), down == Set("lichess", "with fallback"))
      },
      test("the fallback replaces a custom site that's down") {
        for {
          command <- ChessCommand.make(
                       ConfigFactory.parseString("""chessInterface: {url: "http://chess.local"}, fallback: "default"""")
                     )
          up <- command.available.provideSomeEnvironment[Env](_.add(server(isUp = true)))
          // The answer is remembered, so this needs a new command
          other <- ChessCommand.make(ConfigFactory.empty, command.chessInterface)
          down  <- other
                    .copy(fallback = command.fallback)
                    .available
                    .provideSomeEnvironment[Env](_.add(server(isUp = false)))
        } yield assertTrue(up.contains(command.chessInterface), down.contains(Default))
      }
    )
}
