package sbench

import scala.collection.mutable.ListBuffer
import scala.util.Failure
import scala.util.Success
import scala.util.Try

/** Driver of a benchmark run.
  *
  * One runner is for one run, however many suites it is asked for and however a
  * host hands them over, so that every benchmark of that run is reported in the
  * same hand and summed up together.
  *
  * @param suites
  *   Suites to run, in the order they are given
  * @param options
  *   What the run was asked for
  * @param out
  *   Where to write the report
  */
final class Runner(
    val suites: Seq[Suite],
    val options: Options,
    val out: String => Unit,
) {

  /** Every name of the run, which is what a report is laid out against. */
  private lazy val selected: Seq[String] =
    suites.flatMap(suite => wanted(suite).map(Runner.key(suite, _)))

  private lazy val reporter =
    new Reporter(selected, color, options.detailed.getOrElse(selected.length <= Reporter.detailThreshold))

  /** When the run started, which is when its runner was made. */
  private val startedAtMs = System.currentTimeMillis()

  private val recorded = ListBuffer.empty[Results.Benchmark]

  private val unloadedSuites = ListBuffer.empty[Results.Unloaded]

  private var warned = false

  /** Where earlier runs are kept, if anywhere. */
  private val historyPath: Option[String] = options.cache.map(_ + "/history.json")

  /** Earlier runs, read once, when the first result is to be compared. One that
    * cannot be read is said so and taken as empty.
    */
  private lazy val history: Option[History.Store] = historyPath.map { path =>
    History
      .load(path)
      .recover { case error =>
        out(reporter.error("cannot read earlier runs from " + path + ": " + error))
        History.Store.empty
      }
      .get
  }

  /** The baseline asked to be compared with, read once. One that does not exist
    * or cannot be read is said so, and nothing is compared.
    */
  private lazy val reference: Option[History.Store] =
    for {
      name <- options.baseline
      path <- baselinePath(name)
      store <- History.loadExisting(path) match {
        case Success(Some(store)) => Some(store)
        case Success(None) =>
          out(reporter.error(s"no baseline named $name in $path: keep one first with --save-baseline $name"))
          None
        case Failure(error) =>
          out(reporter.error(s"cannot read baseline $name from $path: $error"))
          None
      }
    } yield store

  private lazy val environment: Results.Environment = Results.environment()

  /** Where the baseline of a name is kept, if anywhere. */
  private def baselinePath(name: String): Option[String] = options.cache.map(_ + "/baselines/" + name + ".json")

  /** Measure one suite of the run, reporting each benchmark the options asked
    * for as it goes, where a suite they left out measures nothing.
    */
  def measure(suite: Suite): Seq[(String, Try[Bench.Result])] = synchronized {
    val names = wanted(suite).toSet

    if (names.nonEmpty) warnOnce()

    val results = suite
      .collect(names.contains)
      .map { case (name, result) =>
        val entry = (Runner.key(suite, name), result)
        val record = Results.benchmark(entry._1, Runner.className(suite), suite.optionsOf(name), result)
        val change = options.baseline match {
          case Some(name) => reference.flatMap(History.compareWith(name, _, environment, record, options.noisePct))
          case None => history.flatMap(History.compare(_, environment, record, options.noisePct))
        }
        out(reporter.line(entry, change))
        recorded += record
        entry
      }
      .toVector

    results
  }

  /** Report a suite a host could not load, by the name the host knows it by,
    * which fails the run whatever the options asked to measure.
    */
  def unloadable(name: String, error: Throwable): Unit = synchronized {
    unloadedSuites += Results.unloaded(name, error)
    out(reporter.unloaded(name, error))
  }

  /** Everything this runner recorded, for a host to gather into a run measured
    * in several parts.
    */
  def part: Results.Part = synchronized(Results.Part(recorded.toVector, unloadedSuites.toVector))

  /** How many benchmarks this runner measured, how many of those failed, and
    * how many suites it could not load.
    */
  def tally: Runner.Tally = part.tally

  /** What the run amounts to so far, counting whatever a host gathered from
    * runners other than this one.
    */
  def summary(gathered: Results.Part = Results.Part.none): String = {
    val whole = (part ++ gathered).tally

    synchronized(reporter.summary(whole.total, whole.failed, whole.unloaded))
  }

  /** End the run: save its results where the options asked, and say what it
    * amounted to, counting whatever a host gathered from runners other than
    * this one.
    */
  def conclude(gathered: Results.Part = Results.Part.none): String = {
    val whole = part ++ gathered

    // Kept for the next run, results of benchmarks left out of this one and all
    val kept = for {
      path <- historyPath
      earlier <- history if whole.benchmarks.nonEmpty
    } yield {
      val updated = History.update(earlier, environment, whole.benchmarks, startedAtMs)

      Attempt(Platform.writeFile(path, History.write(updated))) match {
        case Success(_) => None
        case Failure(error) => Some(synchronized(reporter.error("cannot keep results in " + path + ": " + error)))
      }
    }

    // A baseline keeps one result per benchmark, the last one saved
    val baselined = for {
      name <- options.saveBaseline
      path <- baselinePath(name) if whole.benchmarks.nonEmpty
    } yield {
      val written = Attempt {
        val earlier = History.loadExisting(path).get.getOrElse(History.Store.empty)
        Platform.writeFile(path, History.write(History.update(earlier, environment, whole.benchmarks, startedAtMs, 1)))
      }

      synchronized(written match {
        case Success(_) => reporter.note(s"kept as baseline $name")
        case Failure(error) => reporter.error(s"cannot keep baseline $name in $path: $error")
      })
    }

    val saved = options.json.map { path =>
      val run = Results.run(startedAtMs, options.filter, part ++ gathered)

      Attempt(Platform.writeFile(path, Results.write(run))) match {
        case Success(_) => synchronized(reporter.note("results written to " + path))
        case Failure(error) => synchronized(reporter.error("cannot write results to " + path + ": " + error))
      }
    }

    (kept.flatten.toSeq ++ baselined.toSeq ++ saved.toSeq :+ summary(gathered)).mkString("\n")
  }

  /** Say what makes the whole run suspect before its first measurement, and
    * only then, so that a run measuring nothing has nothing to warn of.
    */
  private def warnOnce(): Unit =
    if (!warned) {
      warned = true
      Platform.buildWarning.foreach(text => out(reporter.warning(text)))
    }

  /** Which benchmarks of a suite the options asked for. */
  private def wanted(suite: Suite): Seq[String] =
    suite.names.filter(name => options.selects(Runner.key(suite, name)))

  /** Whether to colorize, as asked or as the environment has it. */
  private def color: Boolean = options.color.getOrElse(Reporter.colorByDefault)
}

object Runner {

  /** How much of a run was measured, as a host gathering several parts counts
    * it.
    */
  final case class Tally(total: Int, failed: Int, unloaded: Int)

  /** How a benchmark is named, both to a filter and in a report. */
  private def key(suite: Suite, name: String): String = suite.label + "." + name

  /** The class a suite is declared as, as a host names it. */
  private def className(suite: Suite): String = suite.getClass.getName.stripSuffix("$")
}
