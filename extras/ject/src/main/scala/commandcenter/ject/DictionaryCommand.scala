package commandcenter.ject

import com.typesafe.config.Config
import commandcenter.command.*
import commandcenter.config.Decoders.*
import commandcenter.tools.Tools
import commandcenter.CCRuntime.Env
import fansi.{Back, Color, Str}
import ject.en.docs.WordDoc
import ject.en.lucene.field.WordField
import ject.en.lucene.WordReader
import ject.lucene.ScoredDoc
import ject.SearchPattern
import org.apache.lucene.index.Term
import org.apache.lucene.queries.function.FunctionScoreQuery
import org.apache.lucene.search.*
import org.apache.lucene.util.QueryBuilder
import zio.*
import zio.stream.ZStream

import java.nio.file.Path
import java.util.Locale

/** English dictionary. `dict <text>` matches headwords by prefix as you type
  * (exact matches first), then definitions. Explicit ject pattern syntax
  * (quotes, `*`, `?`, backticks) goes to ject's own search. Unprefixed lookup
  * of exact headwords is opt-in via `activeSearch`, since plain Latin input is
  * usually meant for other commands.
  */
final case class DictionaryCommand(
    commandNames: List[String],
    luceneIndex: WordReader,
    activeSearch: Boolean,
    activeSearchMinLength: Int,
    maxDefinitions: Int,
    showScore: Boolean
) extends Command[Unit] {
  val commandType: CommandType = CommandType.External.of(getClass)
  val title: String = "Dictionary"

  def preview(searchInput: SearchInput): ZIO[Env, CommandError, PreviewResults[Unit]] =
    searchInput.asPrefixed.filter(_.rest.trim.nonEmpty) match {
      case Some(prefixed) =>
        val text = prefixed.rest.trim
        val stream = SearchPattern(text) match {
          case SearchPattern.Default(_) => prefixSearch(text)
          case pattern                  => luceneIndex.search(pattern)
        }

        ZIO.succeed(results(stream, Scores.high(prefixed.context), text))

      case None =>
        val text = searchInput.input.trim

        if (activeSearch && text.length >= activeSearchMinLength && DictionaryCommand.looksLikeWord(text))
          // Below any matched command or keyword, but above fallbacks like web search (0.35).
          ZIO.succeed(results(headwordSearch(text), Scores.high(searchInput.context) * 0.5, text))
        else
          ZIO.fail(CommandError.NotApplicable)
    }

  private def results(
      stream: ZStream[Any, Throwable, ScoredDoc[WordDoc]],
      score: Double,
      query: String
  ): PreviewResults[Unit] =
    PreviewResults.paginated(
      stream.mapError(CommandError.UnexpectedError(this)).map { word =>
        // Full entry only for the word asked about; partial matches stay short so the list is scannable.
        val isExact = word.doc.terms.exists(_.equalsIgnoreCase(query))

        Preview.unit
          .score(score)
          .onRun(Tools.setClipboard(Option(word.doc.term).filter(_.nonEmpty).getOrElse(query)))
          .renderedAnsi(renderWord(word.doc, word.score, Option.when(!isExact)(maxDefinitions)))
      },
      initialPageSize = 10,
      morePageSize = 50
    )

  // Only exact headword or inflected-form matches, so ordinary input doesn't pull in definition matches.
  private def headwordSearch(text: String): ZStream[Any, Throwable, ScoredDoc[WordDoc]] =
    exactMatches(text).mapAccum(Set.empty[String])(dedupe).collectSome

  /** Entries for `text` itself, followed by the entries they're a form of, so
    * "recieve" brings up "receive" and "ran" brings up "run".
    */
  private def exactMatches(text: String): ZStream[Any, Throwable, ScoredDoc[WordDoc]] =
    ZStream.fromZIO(luceneIndex.take(withPriority(exactQuery(text)), DictionaryCommand.exactLimit)).flatMap { docs =>
      // Stable sort: entries in the typed case first, so "ran" comes before "RAN" and "Ran".
      val ordered = docs.sortBy(d => !d.doc.terms.contains(text))

      ZStream.fromIterable(ordered).flatMap { d =>
        val targets = d.doc.formOf.filterNot(_.equalsIgnoreCase(text))

        ZStream.succeed(d) ++
          ZStream
            .fromIterable(targets)
            .mapZIO { target =>
              val query = new TermQuery(new Term(WordField.Term.entryName, target.toLowerCase(Locale.ROOT)))
              luceneIndex.take(withPriority(query), DictionaryCommand.exactLimit)
            }
            .flattenIterables
      }
    }

  private def dedupe(seen: Set[String], d: ScoredDoc[WordDoc]): (Set[String], Option[ScoredDoc[WordDoc]]) =
    (seen + d.doc.id, Option.when(!seen.contains(d.doc.id))(d))

  /** Exact headword matches (and what they're forms of), then headwords
    * starting with `text` (shortest first), then definition matches for reverse
    * lookup. If no headword matches, close spellings stand in for the first
    * two. Each entry appears once, at its best position.
    */
  private def prefixSearch(text: String): ZStream[Any, Throwable, ScoredDoc[WordDoc]] = {
    val term = text.toLowerCase(Locale.ROOT)

    val prefixQuery = new BooleanQuery.Builder()
      .add(new PrefixQuery(new Term(WordField.Term.entryName, term)), BooleanClause.Occur.SHOULD)
      .add(new PrefixQuery(new Term(WordField.AlternateForm.entryName, term)), BooleanClause.Occur.SHOULD)
      .build()

    // Prefix queries are constant-score, so Lucene returns ties in index order. Reranking a bounded
    // set by length puts "ice cream" ahead of "ice cream parlour" for `ice cr`.
    val prefixMatches = ZStream
      .fromZIO(luceneIndex.take(withPriority(prefixQuery), DictionaryCommand.prefixRerankLimit))
      .flatMap(docs => ZStream.fromIterable(docs.sortBy(d => (d.doc.term.length, -d.score))))

    val definitionMatches =
      Option(DictionaryCommand.queryBuilder.createBooleanQuery(WordField.Definition.entryName, text))
        .fold[ZStream[Any, Throwable, ScoredDoc[WordDoc]]](ZStream.empty)(q => luceneIndex.search(withPriority(q)))

    val headwordMatches = exactMatches(text) ++ prefixMatches

    (headwordMatches.orElseIfEmpty(fuzzySearch(term)) ++ definitionMatches)
      .mapAccum(Set.empty[String])(dedupe)
      .collectSome
  }

  // Ranked by our own edit distance since FuzzyQuery's blended scores favour frequent terms over close ones.
  private def fuzzySearch(term: String): ZStream[Any, Throwable, ScoredDoc[WordDoc]] =
    DictionaryCommand.maxEdits(term) match {
      case 0        => ZStream.empty
      case maxEdits =>
        val query = new BooleanQuery.Builder()
          .add(new FuzzyQuery(new Term(WordField.Term.entryName, term), maxEdits), BooleanClause.Occur.SHOULD)
          .add(new FuzzyQuery(new Term(WordField.AlternateForm.entryName, term), maxEdits), BooleanClause.Occur.SHOULD)
          .build()

        ZStream
          .fromZIO(luceneIndex.take(withPriority(query), DictionaryCommand.fuzzyLimit))
          .flatMap { docs =>
            ZStream.fromIterable(docs.sortBy { d =>
              (d.doc.terms.map(t => DictionaryCommand.editDistance(term, t.toLowerCase(Locale.ROOT))).min, -d.score)
            })
          }
    }

  private def exactQuery(text: String): Query = {
    val term = text.toLowerCase(Locale.ROOT)

    new BooleanQuery.Builder()
      .add(new BoostQuery(new TermQuery(new Term(WordField.Term.entryName, term)), 2), BooleanClause.Occur.SHOULD)
      .add(new TermQuery(new Term(WordField.AlternateForm.entryName, term)), BooleanClause.Occur.SHOULD)
      .build()
  }

  // Scales by source dictionary priority, as ject's own reader does, so WordNet outranks kaikki on ties.
  private def withPriority(query: Query): Query =
    FunctionScoreQuery.boostByValue(query, DoubleValuesSource.fromDoubleField(WordField.Priority.entryName))

  def renderWord(word: WordDoc, score: Double, maxDefinitions: Option[Int]): Str = {
    val term = Color.Blue(word.term)
    // Kaikki pronunciations come wrapped in slashes and WordNet ones don't, so normalize before wrapping.
    val pronunciation =
      word.pronunciations.headOption.map(p => Color.Green(s"/${p.stripPrefix("/").stripSuffix("/")}/"))
    val partsOfSpeech = Str.join(word.partsOfSpeech.map(Back.DarkGray(_)), " ")

    val header = Str.join(
      Seq(term) ++ pronunciation ++ Option.when(partsOfSpeech.length > 0)(partsOfSpeech) ++
        Option.when(showScore)(Color.DarkGray("%1.2f".format(score))),
      " "
    )

    val shown = maxDefinitions.fold(word.definitions)(word.definitions.take)
    val hiddenCount = word.definitions.length - shown.length

    val definitions = shown match {
      case Seq(d) => Str(d)
      case ds     => Str.join(ds.zipWithIndex.map { case (d, i) => Color.LightGray(s"${i + 1}") ++ " " ++ d }, "\n")
    }

    val more = Option.when(hiddenCount > 0)(Color.DarkGray(s"… $hiddenCount more"))

    val synonyms = Option.when(word.synonyms.nonEmpty) {
      val extra = if (word.synonyms.length > 8) ", …" else ""
      Color.DarkGray(s"syn: ${word.synonyms.take(8).mkString(", ")}$extra")
    }

    Str.join(Seq(header, definitions) ++ more ++ synonyms, "\n")
  }
}

object DictionaryCommand extends CommandPlugin[DictionaryCommand] {

  // Latin letters with the punctuation that shows up in headwords ("don't", "well-being", "ice cream").
  private val prefixRerankLimit = 200

  private val fuzzyLimit = 50

  private val exactLimit = 50

  // Short words are within 2 edits of too many others for suggestions to mean anything.
  private def maxEdits(term: String): Int =
    if (term.length < 3) 0
    else if (term.length < 6) 1
    else 2

  /** Optimal string alignment distance: Levenshtein plus adjacent
    * transpositions, matching what FuzzyQuery counts as one edit.
    */
  def editDistance(a: String, b: String): Int = {
    val d = Array.tabulate(a.length + 1, b.length + 1)((i, j) => if (i == 0) j else if (j == 0) i else 0)

    for {
      i <- 1 to a.length
      j <- 1 to b.length
    } {
      val cost = if (a(i - 1) == b(j - 1)) 0 else 1
      d(i)(j) = math.min(math.min(d(i - 1)(j) + 1, d(i)(j - 1) + 1), d(i - 1)(j - 1) + cost)

      if (i > 1 && j > 1 && a(i - 1) == b(j - 2) && a(i - 2) == b(j - 1))
        d(i)(j) = math.min(d(i)(j), d(i - 2)(j - 2) + 1)
    }

    d(a.length)(b.length)
  }

  private val queryBuilder = new QueryBuilder(WordDoc.docDecoder.analyzer)

  private val wordPattern = """\p{IsLatin}[\p{IsLatin}'’\- ]*""".r

  def looksLikeWord(text: String): Boolean =
    wordPattern.matches(text) && text.count(_ == ' ') <= 2

  def make(config: Config): ZIO[Scope, CommandPluginError, DictionaryCommand] =
    for {
      commandNames          <- commandNames(config, "dict", "d", "define")
      dictionaryPath        <- config.getZIO[Path]("dictionaryPath")
      luceneIndex           <- WordReader.make(dictionaryPath).mapError(CommandPluginError.UnexpectedException.apply)
      activeSearch          <- config.getZIO("activeSearch", false)
      activeSearchMinLength <- config.getZIO("activeSearchMinLength", 3)
      maxDefinitions        <- config.getZIO("maxDefinitions", 3)
      showScore             <- config.getZIO("showScore", false)
    } yield DictionaryCommand(
      commandNames,
      luceneIndex,
      activeSearch,
      activeSearchMinLength,
      maxDefinitions,
      showScore
    )
}
