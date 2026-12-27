package sbench

import scala.util.Failure
import scala.util.Success
import scala.util.Try

/** Formatter of benchmark results.
  *
  * @param names
  *   Every name the suite may report
  * @param color
  *   Whether to colorize
  * @param detailed
  *   Whether to spell a result over several lines
  */
private[sbench] final class Reporter(
    val names: Seq[String],
    val color: Boolean = Reporter.colorByDefault,
    val detailed: Boolean = true,
) {

  private val width: Int = if (names.isEmpty) 0 else names.map(_.length).max

  /** One measured benchmark, or the failure in its place, with how it compares
    * with earlier runs if it does.
    */
  def line(measured: (String, Try[Bench.Result]), change: Option[History.Change] = None): String = {
    val (name, result) = measured
    val rendered = result match {
      case Success(value) => if (detailed) detail(name, value, change) else compact(name, value, change)
      case Failure(error) =>
        fansi.Str(
          fansi.Bold.On(fansi.Str(Reporter.pad(name, width))),
          fansi.Str("  "),
          fansi.Color.Red("failed: " + Reporter.message(error)),
        )
    }
    if (color) rendered.render else rendered.plainText
  }

  /** Something that holds for the whole run and casts doubt on its results. */
  def warning(text: String): String = {
    val rendered = fansi.Color.Yellow("warning: " + text)
    if (color) rendered.render else rendered.plainText
  }

  /** Something worth knowing that is no result of its own. */
  def note(text: String): String = {
    val rendered = fansi.Color.DarkGray(text)
    if (color) rendered.render else rendered.plainText
  }

  /** Something that went wrong apart from any one benchmark. */
  def error(text: String): String = {
    val rendered = fansi.Color.Red(text)
    if (color) rendered.render else rendered.plainText
  }

  /** A suite that could not be loaded, in place of whatever it holds. */
  def unloaded(name: String, error: Throwable): String = {
    val rendered = fansi.Str(
      fansi.Bold.On(fansi.Str(name)),
      fansi.Str("  "),
      fansi.Color.Red("cannot load: " + Reporter.message(error)),
    )
    if (color) rendered.render else rendered.plainText
  }

  /** What a completed run amounted to. */
  def summary(measured: Seq[(String, Try[Bench.Result])]): String =
    summary(measured.length, measured.count(_._2.isFailure))

  /** What a run of this tally amounted to, for one gathered in several parts.
    */
  def summary(total: Int, failed: Int, unloaded: Int = 0): String = {
    val text =
      Reporter.count(total) + (if (total == 1) " benchmark" else " benchmarks") +
        (if (failed > 0) ", " + Reporter.count(failed) + " failed" else "") +
        (if (unloaded > 0)
           ", " + Reporter.count(unloaded) + (if (unloaded == 1) " suite" else " suites") + " not loaded"
         else "")

    val rendered = if (failed > 0 || unloaded > 0) fansi.Color.Red(text) else fansi.Str(text)
    if (color) rendered.render else rendered.plainText
  }

  /** Several lines: the estimate with its interval, then what it rests on. */
  private def detail(name: String, result: Bench.Result, change: Option[History.Change]): fansi.Str = {
    val rows = Seq.newBuilder[fansi.Str]

    rows += triple(
      "time:  ",
      Reporter.duration(result.lowNs),
      Reporter.duration(result.estimateNs),
      Reporter.duration(result.highNs),
    )

    // The slowest time is the lowest throughput, so the bounds swap over.
    for {
      low <- result.throughputAt(result.highNs)
      mid <- result.throughputAt(result.estimateNs)
      high <- result.throughputAt(result.lowNs)
    } rows += triple(
      "thrpt: ",
      Reporter.rate(low, result.work),
      Reporter.rate(mid, result.work),
      Reporter.rate(high, result.work),
    )

    val stats = fansi.Str(
      "median " + Reporter.duration(result.medianNs) +
        "  sd " + Reporter.duration(result.stdDevNs) +
        " (" + Reporter.sig(result.relStdDevPct) + "%)" + outlierText(result.outliers)
    )
    rows +=
      (if (unsettled(result)) fansi.Color.Yellow(fansi.Str("stats:  ") ++ stats)
       else fansi.Color.DarkGray("stats:") ++ fansi.Str("  ") ++ stats)

    rows += fansi.Color.DarkGray("plan:") ++ fansi.Str("   ") ++ fansi.Str(plan(result))

    change.foreach(change => rows ++= Reporter.changeRows(change, throughput = result.throughput.isDefined))

    val lines = rows.result()
    val head = fansi.Bold.On(fansi.Str(Reporter.pad(name, width))) ++ fansi.Str("  ") ++ lines.head
    lines.tail.foldLeft(head)((acc, row) =>
      acc ++ fansi.Str("\n") ++ fansi.Str(Reporter.pad("", width)) ++ fansi.Str("  ") ++ row
    )
  }

  /** One line: the estimate, how far it is to be trusted, and what it took. */
  private def compact(name: String, result: Bench.Result, change: Option[History.Change]): fansi.Str = {
    val error =
      if (result.estimateNs == 0.0) ""
      else " +-" + Reporter.sig(result.errorNs / result.estimateNs * 100.0) + "%"
    val trailer =
      result.throughput.map(rate => "  " + Reporter.rate(rate, result.work)).getOrElse("") +
        outlierText(result.outliers)

    fansi.Str(
      fansi.Bold.On(fansi.Str(Reporter.pad(name, width))),
      fansi.Str("  "),
      fansi.Bold.On(fansi.Str(Reporter.duration(result.estimateNs))),
      if (unsettled(result)) fansi.Color.Yellow(fansi.Str(error)) else fansi.Str(error),
      fansi.Color.DarkGray("  " + plan(result)),
      if (unsettled(result)) fansi.Color.Yellow(fansi.Str(trailer)) else fansi.Str(trailer),
      change.fold(fansi.Str(""))(change => fansi.Str("  ") ++ Reporter.changeBrief(change)),
    )
  }

  private def triple(label: String, low: String, mid: String, high: String): fansi.Str =
    fansi.Str(
      fansi.Color.DarkGray(label.trim),
      fansi.Str(" " * (label.length - label.trim.length + 1)),
      fansi.Str("["),
      fansi.Str(low),
      fansi.Str(" "),
      fansi.Bold.On(fansi.Str(mid)),
      fansi.Str(" "),
      fansi.Str(high),
      fansi.Str("]"),
    )

  private def plan(result: Bench.Result): String = {
    val iterations = result.samples.map(_.iterations)
    val counts =
      if (iterations.min == iterations.max) Reporter.count(iterations.min)
      else Reporter.count(iterations.min) + ".." + Reporter.count(iterations.max)
    Reporter.count(result.sampleCount) + "x" + counts +
      (if (result.threads > 1) " on " + Reporter.count(result.threads) + " threads" else "") +
      result.rSquared.fold("")(r => "  R2 " + Reporter.sig(r))
  }

  private def outlierText(outliers: Bench.Outliers): String =
    if (outliers.total == 0) ""
    else {
      val parts = Seq(
        if (outliers.mild > 0) Some(Reporter.count(outliers.mild) + " mild") else None,
        if (outliers.severe > 0) Some(Reporter.count(outliers.severe) + " severe") else None,
      ).flatten
      "  " + parts.mkString(", ") + " outlier" + (if (outliers.total == 1) "" else "s")
    }

  /** Whether the numbers never settled, which is the one judgement a report can
    * make without a baseline to compare against.
    */
  private def unsettled(result: Bench.Result): Boolean = Reporter.unsettledBy(result).nonEmpty
}

private[sbench] object Reporter {

  /** How a result compares with earlier runs, in a few words. */
  def changeBrief(change: History.Change): fansi.Str = change match {
    case compared: History.Compared =>
      paint(compared.verdict)(percent(compared.ratio) + " " + compared.verdict.word)
    case History.Restarted(_) => fansi.Color.DarkGray("history restarted")
    case History.Incomparable(_, _) => fansi.Color.DarkGray("not compared")
  }

  /** How a result compares with earlier runs, with what it rests on: the change
    * in time and, for a benchmark that declared its work, in throughput, whose
    * ends swap over as they do for the estimate.
    */
  def changeRows(change: History.Change, throughput: Boolean): Seq[fansi.Str] = {
    val label = fansi.Color.DarkGray("change:") ++ fansi.Str(" ")
    val indent = fansi.Str(" " * "change: ".length)

    change match {
      case compared: History.Compared =>
        val against = compared.against match {
          case History.Runs(1) => "the last run"
          case History.Runs(count) => "the median of the last " + count + " runs"
          case History.Named(name) => "baseline " + name
        }
        val verdict = fansi.Str("  ") ++ paint(compared.verdict)(compared.verdict.word) ++
          fansi.Color.DarkGray(" against " + against + ", noise " + plain(compared.noisePct) + "%")
        val time = bounds(compared.low, compared.ratio, compared.high)

        if (!throughput) Seq(label ++ time ++ verdict)
        else
          Seq(
            label ++ fansi.Color.DarkGray("time  ") ++ time ++ verdict,
            indent ++ fansi.Color
              .DarkGray("thrpt ") ++ bounds(1.0 / compared.high, 1.0 / compared.ratio, 1.0 / compared.low),
          )
      case History.Restarted(reason) => Seq(label ++ fansi.Color.DarkGray("history restarted, " + reason))
      case History.Incomparable(name, reason) =>
        Seq(label ++ fansi.Color.DarkGray("not compared with baseline " + name + ", " + reason))
    }
  }

  private def bounds(low: Double, mid: Double, high: Double): fansi.Str =
    fansi.Str(
      fansi.Str("["),
      fansi.Str(percent(low)),
      fansi.Str(" "),
      fansi.Bold.On(fansi.Str(percent(mid))),
      fansi.Str(" "),
      fansi.Str(percent(high)),
      fansi.Str("]"),
    )

  private def paint(verdict: History.Verdict)(text: String): fansi.Str = verdict match {
    case History.Verdict.Slower => fansi.Color.Red(text)
    case History.Verdict.Faster => fansi.Color.Green(text)
    case History.Verdict.Same => fansi.Color.DarkGray(text)
    case History.Verdict.Uncertain => fansi.Color.Yellow(text)
  }

  /** A number without the zeros its significant digits would trail. */
  private def plain(value: Double): String = {
    val text = sig(value)
    if (text.contains('.')) text.reverse.dropWhile(_ == '0').dropWhile(_ == '.').reverse else text
  }

  /** A ratio as a signed change in percent. Beyond ten times as slow it says
    * only that: such a bound comes of an earlier interval reaching down to
    * nothing, and its digits would mean nothing either.
    */
  private def percent(ratio: Double): String = {
    val change = (ratio - 1.0) * 100.0
    if (!(change <= 1000.0)) ">+1000%"
    else (if (change >= 0.0) "+" else "-") + plain(math.abs(change)) + "%"
  }

  /** Why a result should not be taken at face value, which turns its line
    * yellow: samples spread by a tenth or more, more than one in ten of them
    * outliers, or a fitted line that explains them poorly.
    */
  def unsettledBy(result: Bench.Result): List[String] =
    List(
      "relStdDev" -> (result.relStdDevPct >= 10.0),
      "outliers" -> (result.outliers.total * 10 > result.sampleCount),
      "fit" -> result.rSquared.exists(_ < 0.99),
    ).collect { case (reason, true) => reason }

  /** Beyond this many benchmarks a reporter defaults to one line each. */
  val detailThreshold: Int = 20

  /** Whether to colorize, honouring the `NO_COLOR` convention. */
  val colorByDefault: Boolean = Platform.env("NO_COLOR").isEmpty

  /** What went wrong, in a word or as the error has it. */
  private def message(error: Throwable): String = Option(error.getMessage).getOrElse(error.toString)

  private def pad(text: String, width: Int): String =
    if (text.length >= width) text else text + " " * (width - text.length)

  /** Nanoseconds in the largest unit that keeps the value above one. */
  private def duration(ns: Double): String =
    if (ns < 1e3) sig(ns) + " ns"
    else if (ns < 1e6) sig(ns / 1e3) + " us"
    else if (ns < 1e9) sig(ns / 1e6) + " ms"
    else sig(ns / 1e9) + " s"

  /** Work units per second, scaled by the kind of unit. */
  private def rate(unitsPerSecond: Double, work: Bench.Work): String = work match {
    case Bench.Work.Bytes(_) => binary(unitsPerSecond) + "/s"
    case _ => si(unitsPerSecond) + " ops/s"
  }

  /** Bytes grow in powers of two, as criterion reports them. */
  private def binary(value: Double): String =
    if (value < 1024.0) sig(value) + " B"
    else if (value < 1024.0 * 1024) sig(value / 1024.0) + " KiB"
    else if (value < 1024.0 * 1024 * 1024) sig(value / (1024.0 * 1024)) + " MiB"
    else sig(value / (1024.0 * 1024 * 1024)) + " GiB"

  private def si(value: Double): String =
    if (value < 1e3) sig(value)
    else if (value < 1e6) sig(value / 1e3) + "K"
    else if (value < 1e9) sig(value / 1e6) + "M"
    else sig(value / 1e9) + "G"

  /** Four significant digits, without using a JVM-specific
    * `java.util.Formatter`.
    */
  private def sig(value: Double): String = {
    val decimals =
      if (value >= 1e3) 0
      else if (value >= 1e2) 1
      else if (value >= 1e1) 2
      else 3
    val factor = math.pow(10, decimals.toDouble)
    val rounded = math.round(value * factor) / factor
    if (decimals == 0) math.round(rounded).toString
    else {
      val text = rounded.toString
      val dot = text.indexOf('.')
      val have = if (dot < 0) 0 else text.length - dot - 1
      (if (dot < 0) text + "." else text) + ("0" * (decimals - have))
    }
  }

  /** Thousands separated, so counts stay readable. */
  private def count(value: Long): String = {
    val digits = value.toString
    val head = digits.length % 3
    val groups =
      (if (head == 0) Nil else List(digits.take(head))) ++ digits.drop(head).grouped(3).toList
    groups.mkString(",")
  }
}
