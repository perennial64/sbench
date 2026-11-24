package sbench.framework

import scala.collection.mutable.ListBuffer
import scala.util.Try

import sbench.Bench
import sbench.Suite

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
private[framework] final class Runner(
    val suites: Seq[Suite],
    val options: Options,
    val out: String => Unit,
) {

  /** Every name of the run, which is what a report is laid out against. */
  private lazy val selected: Seq[String] =
    suites.flatMap(suite => wanted(suite).map(Runner.key(suite, _)))

  private lazy val reporter =
    new Reporter(selected, color, options.detailed.getOrElse(selected.length <= Reporter.detailThreshold))

  private val measured = ListBuffer.empty[(String, Try[Bench.Result])]

  /** Measure one suite of the run, reporting each benchmark the options asked
    * for as it goes, where a suite they left out measures nothing.
    */
  def measure(suite: Suite): Seq[(String, Try[Bench.Result])] = synchronized {
    val names = wanted(suite).toSet

    val results = suite
      .collect(names.contains)
      .map { (name, result) =>
        val entry = (Runner.key(suite, name), result)
        out(reporter.line(entry))
        entry
      }
      .toVector

    measured ++= results
    results
  }

  /** What the run amounts to so far. */
  def summary(): String = synchronized(reporter.summary(measured.toList))

  /** Which benchmarks of a suite the options asked for. */
  private def wanted(suite: Suite): Seq[String] =
    suite.names.filter(name => options.selects(Runner.key(suite, name)))

  /** Whether to colorize, as asked or as the environment has it. */
  private def color: Boolean = options.color.getOrElse(Reporter.colorByDefault)
}

private[framework] object Runner {

  /** How a benchmark is named, both to a filter and in a report. */
  private def key(suite: Suite, name: String): String = suite.label + "." + name
}
