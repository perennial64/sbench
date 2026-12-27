package sbench

import mainargs.Flag
import mainargs.ParserForClass
import mainargs.arg

/** Global benchmark runner options.
  *
  * @param filter
  *   Patterns to match against the `SuiteLabel.benchName` of every benchmark,
  *   where no pattern at all runs them all
  * @param color
  *   Explicit reporter colors override, defaulting to the `NO_COLOR` variable
  * @param detailed
  *   Explicit override of whether to spell a result over several lines
  * @param json
  *   File to also write every result to, as JSON, once the run is over
  * @param cache
  *   Directory to keep results in between runs, to compare each benchmark with
  *   its earlier runs
  * @param noisePct
  *   Changes from earlier runs smaller than this percentage count as noise
  * @param saveBaseline
  *   Name to also keep this run's results under, as a baseline to compare with
  * @param baseline
  *   Name of the baseline to compare with, rather than with recent runs
  */
final case class Options(
    filter: Seq[String] = Nil,
    color: Option[Boolean] = None,
    detailed: Option[Boolean] = None,
    json: Option[String] = None,
    cache: Option[String] = None,
    noisePct: Double = History.defaultNoisePct,
    saveBaseline: Option[String] = None,
    baseline: Option[String] = None,
) {

  /** Whether a benchmark, named as `SuiteLabel.benchName`, was asked for.
    *
    * A pattern matches a name whole, with `*` standing for any run of
    * characters and `?` for any one. A pattern may be negated with a leading
    * `!`, which wins over every other pattern.
    */
  def selects(name: String): Boolean = {
    val (excluded, included) = filter.partition(_.startsWith("!"))

    (included.isEmpty || included.exists(Options.matches(_, name))) &&
    !excluded.exists(pattern => Options.matches(pattern.drop(1), name))
  }
}

object Options {

  private final case class Args(
      @arg(short = 'f', doc = "Run only benchmarks matching this pattern")
      filter: Seq[String] = Nil,
      @arg(doc = "Colorize the report, whatever NO_COLOR says")
      color: Flag = Flag(),
      @arg(name = "no-color", doc = "Leave the report uncolored")
      noColor: Flag = Flag(),
      @arg(doc = "Spell every result over several lines")
      detailed: Flag = Flag(),
      @arg(doc = "Keep every result to one line")
      compact: Flag = Flag(),
      @arg(doc = "Also write every result to this file, as JSON")
      json: Option[String] = None,
      @arg(doc = "Keep results in this directory, to compare each benchmark with its earlier runs")
      cache: Option[String] = None,
      @arg(name = "no-cache", doc = "Neither compare with earlier runs nor keep this one")
      noCache: Flag = Flag(),
      @arg(doc = "Count changes from earlier runs smaller than this percentage as noise (default 5)")
      noise: Option[Double] = None,
      @arg(name = "save-baseline", doc = "Also keep this run's results as the baseline of this name")
      saveBaseline: Option[String] = None,
      @arg(doc = "Compare with the baseline of this name rather than with recent runs")
      baseline: Option[String] = None,
      @arg(doc = "Print this help")
      help: Flag = Flag(),
  )

  private val parser = ParserForClass[Args]

  /** Why no [[Options]] came of command line input, with the text to show for
    * it.
    */
  sealed trait Refused { def text: String }

  /** What `--help` asked for, which is not a failure. */
  final case class Help(text: String) extends Refused

  /** What was wrong with the input, which fails the run. */
  final case class Invalid(text: String) extends Refused

  /** Try to parse [[Options]] from command line input. */
  def parse(args: Array[String]): Either[Refused, Options] =
    parser
      // A later option wins over an earlier one, as one a user adds over the
      // defaults a build tool passes
      .constructEither(args.toIndexedSeq, allowRepeats = true, autoPrintHelpAndExit = None)
      .left
      .map(Invalid(_))
      .flatMap(read)

  private def read(args: Args): Either[Refused, Options] =
    if (args.help.value) Left(Help(parser.helpText(customName = "sbench")))
    else
      for {
        color <- either(args.color, args.noColor, "--color", "--no-color")
        detailed <- either(args.detailed, args.compact, "--detailed", "--compact")
        noise <- args.noise match {
          case Some(pct) if !(pct >= 0.0 && pct < 100.0) => Left(Invalid(s"--noise must be a percentage, got $pct"))
          case other => Right(other.getOrElse(History.defaultNoisePct))
        }
        cache = if (args.noCache.value) None else args.cache
        _ <- (args.saveBaseline.toList ++ args.baseline).find(!History.validName(_)) match {
          case Some(name) => Left(Invalid(s"a baseline is named with letters, digits, '.', '_' and '-', not '$name'"))
          case None => Right(())
        }
        _ <-
          if (cache.isEmpty && (args.saveBaseline.isDefined || args.baseline.isDefined))
            Left(Invalid("baselines are kept in the cache directory: give --cache <dir>, or leave out --no-cache"))
          else Right(())
      } yield Options(args.filter, color, detailed, args.json, cache, noise, args.saveBaseline, args.baseline)

  private def either(yes: Flag, no: Flag, yesName: String, noName: String): Either[Refused, Option[Boolean]] =
    if (yes.value && no.value) Left(Invalid(s"$yesName and $noName contradict each other"))
    else if (yes.value) Right(Some(true))
    else if (no.value) Right(Some(false))
    else Right(None)

  /** Whether a glob pattern spells a name whole. */
  private def matches(pattern: String, name: String): Boolean = {
    val regex = new StringBuilder("^")

    pattern.foreach {
      case '*' => regex ++= ".*"
      case '?' => regex += '.'
      case char =>
        if ("\\^$.|+()[]{}".contains(char)) regex += '\\'
        regex += char
    }

    name.matches(regex.append('$').toString)
  }
}
