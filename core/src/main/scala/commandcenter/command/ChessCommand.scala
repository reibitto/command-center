package commandcenter.command

import com.typesafe.config.Config
import commandcenter.command.ChessCommand.ChessInterface
import commandcenter.config.Decoders.*
import commandcenter.event.KeyboardShortcut
import commandcenter.tools.Tools
import commandcenter.util.ProcessUtil
import commandcenter.CCRuntime.Env
import enumeratum.{CirceEnum, Enum, EnumEntry}
import enumeratum.EnumEntry.LowerCamelcase
import sttp.model.internal.Rfc3986
import zio.*

import java.nio.file.Path
import scala.util.matching.Regex

final case class ChessCommand(
    title: String,
    override val commandNames: List[String],
    override val shortcuts: Set[KeyboardShortcut],
    chessInterface: ChessInterface,
    firefoxPath: Option[Path]
) extends Command[Unit] {
  val commandType: CommandType = CommandType.ChessCommand

  def openChessAnalysis(text: String): Task[Unit] = {
    val url = chessInterface.url(chessInterface.parse(text))

    ProcessUtil.openBrowser(url, firefoxPath)
  }

  def preview(searchInput: SearchInput): ZIO[Env, CommandError, PreviewResults[Unit]] =
    for {
      input         <- searchInput.keyword
      clipboardText <- Tools.getClipboard.orElseSucceed("").map(_.trim)
    } yield PreviewResults.one(
      Preview.unit
        .onRun(
          openChessAnalysis(clipboardText)
        )
        .score(Scores.veryHigh(input.context))
    )
}

object ChessCommand extends CommandPlugin[ChessCommand] {

  val encodeQuery: String => String =
    Rfc3986.encode(Rfc3986.Query -- Set('&', '='), spaceAsPlus = false, encodePlus = true)

  val fenRegex: Regex = """(?i)([1-8PNBRQK]+/){7}[1-8PNBRQK]+( [WB])?( [KQ\-]+)?( [A-H1-8\-]+)?( \d+ \d+)?""".r

  val extractFenRegex: Regex = """\[FEN "(.+?)"\]""".r

  // TODO: Properly detect a PGN string. This is an extremely lazy "good enough" filter.
  def isPgn(text: String): Boolean =
    text.startsWith("1.") || text.contains("[Result") || ChessState.Pgn.tagRegex.findPrefixMatchOf(text).isDefined

  def extractFenFromPgn(pgnText: String): Option[String] =
    extractFenRegex.findFirstMatchIn(pgnText).map(_.group(1))

  sealed trait ChessState

  object ChessState {
    final case class Fen(value: String) extends ChessState

    object Fen {

      def parse(text: String): Option[Fen] =
        fenRegex
          .findFirstMatchIn(text)
          .map { m =>
            Fen(m.group(0))
          }
          .orElse(
            Pgn.parse(text).flatMap(p => extractFenFromPgn(p.value)).map(Fen(_))
          )
    }

    final case class Pgn(value: String) extends ChessState {

      lazy val tags: Map[String, String] =
        Pgn.tagRegex
          .findAllMatchIn(value)
          .map { m =>
            m.group(1) -> m.group(2).trim
          }
          .toMap

      /** Tries to determine whether the player is from the white perspective or
        * not. This isn't necessarily an absolute thing, but we try to make the
        * best guess.
        */
      def isPlayerWhite: Boolean =
        // chesstempo.com (and others) marks you as "player" for their puzzles.
        !tags.get("Black").exists(_.equalsIgnoreCase("player"))

      def isPlayerBlack: Boolean = !isPlayerWhite

      /** The PGN without comments and without tags that don't affect the
        * starting position.
        */
      def compact: String =
        Pgn.commentOrTagRegex
          .replaceAllIn(
            value,
            m => if (Pgn.positionTags.contains(m.group(1))) Regex.quoteReplacement(m.matched) else " "
          )
          .replaceAll("\\s+", " ")
          .trim
    }

    object Pgn {

      val tagRegex: Regex = """\[(\w+)\s+"(.*?)"\]""".r

      // Alternation so a tag value containing `{` or `;` isn't mistaken for a comment, and vice versa.
      private val commentOrTagRegex: Regex = ("""\{[^}]*\}|;[^\n]*|""" + tagRegex.regex).r

      private val positionTags: Set[String] = Set("SetUp", "FEN", "Variant")

      def parse(text: String): Option[Pgn] =
        Option.when(isPgn(text))(Pgn(text))
    }
  }

  sealed trait ChessInterface extends EnumEntry with LowerCamelcase {

    def parse(text: String): Option[ChessState] =
      ChessState.Pgn.parse(text).orElse(ChessState.Fen.parse(text))

    def url(state: Option[ChessState]): String
  }

  object ChessInterface extends Enum[ChessInterface] with CirceEnum[ChessInterface] {

    case object Default extends ChessInterface {

      def url(state: Option[ChessState]): String =
        state match {
          case Some(_: ChessState.Pgn) => ChessCom.url(state)
          case _                       => Lichess.url(state)
        }
    }

    case object ChessCom extends ChessInterface {

      def url(state: Option[ChessState]): String =
        state match {
          case Some(p @ ChessState.Pgn(pgn)) =>
            val encodedQuery = encodeQuery(pgn)
            s"https://www.chess.com/analysis?flip=${p.isPlayerBlack}&pgn=$encodedQuery"

          case Some(ChessState.Fen(fen)) =>
            s"https://www.chess.com/analysis?flip=false&fen=${encodeQuery(fen)}"

          case None =>
            "https://www.chess.com/analysis"
        }
    }

    case object Lichess extends ChessInterface {

      val analysisUrl: String = "https://lichess.org/analysis"

      // Lichess truncates the still-encoded path to this length before decoding it (UserAnalysis.pgn in lila).
      private val maxPgnPathLength: Int = 5000

      private val encodePathSegment: String => String =
        Rfc3986.encode(Rfc3986.PathSegment, encodePlus = true)

      def url(state: Option[ChessState]): String =
        state match {
          case Some(ChessState.Fen(fen)) =>
            val encodedQuery = fen.replace(' ', '_')
            s"$analysisUrl/$encodedQuery"

          case Some(pgn: ChessState.Pgn) =>
            // Lichess ignores PGN comments on import, so they only cost URL length. It decodes `_` as a space.
            val path = encodePathSegment(pgn.compact.replace(' ', '_'))
            val color = if (pgn.isPlayerBlack) "black" else "white"

            if (path.length <= maxPgnPathLength) s"$analysisUrl/pgn/$path?color=$color"
            else analysisUrl

          case None =>
            analysisUrl
        }
    }

    lazy val values: IndexedSeq[ChessInterface] = findValues
  }

  def make(config: Config): IO[CommandPluginError, ChessCommand] =
    for {
      title          <- config.getZIO("title", "Chess Analysis")
      commandNames   <- commandNames(config)
      shortcuts      <- shortcuts(config)
      chessInterface <- config.getZIO[ChessInterface]("chessInterface", ChessInterface.Default)
      firefoxPath    <- config.getZIO[Option[Path]]("firefoxPath")
    } yield ChessCommand(title, commandNames, shortcuts, chessInterface, firefoxPath)
}
