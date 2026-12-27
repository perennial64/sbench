package sbench

import scala.util.Try

import upickle.default.ReadWriter
import upickle.default.macroRW
import upickle.implicits.serializeDefaults

/** Earlier runs of each benchmark, kept between runs to tell a real change from
  * noise.
  *
  * A new result is compared with the median of the last few runs rather than
  * with the last one alone, so that one lucky or unlucky run does not make the
  * next look like a change. What counts as noise is a floor, widened by how
  * much the benchmark itself has wandered from run to run.
  */
private[sbench] object History {

  /** Version of the history file, raised whenever a change would misread an old
    * one.
    */
  final val schema = 1

  /** How many runs of a benchmark are kept to compare against. */
  final val kept = 5

  /** Runs needed before a benchmark's own spread is trusted to widen the noise
    * margin.
    */
  final val spreadRuns = 3

  /** Changes smaller than this, in percent, count as noise unless asked
    * otherwise. Runs of the same code on a desktop wander by about this much.
    */
  final val defaultNoisePct = 5.0

  /** One earlier run of a benchmark: its estimate and interval, and when. */
  @serializeDefaults(true)
  final case class Point(ns: Double, lowNs: Double, highNs: Double, atMs: Long)

  /** The runs of one benchmark, with what they ran on and with: a change of
    * either starts the history over.
    */
  @serializeDefaults(true)
  final case class Track(
      name: String,
      environment: Results.Environment,
      settings: Results.Settings,
      points: Seq[Point],
  )

  @serializeDefaults(true)
  final case class Store(sbench: Int, tracks: Seq[Track]) {
    def track(name: String): Option[Track] = tracks.find(_.name == name)
  }

  object Store {
    val empty: Store = Store(schema, Nil)
  }

  /** How a result compares with the history of its benchmark. */
  sealed trait Change

  /** Compared with earlier results.
    *
    * @param ratio
    *   This run's estimate over the earlier one
    * @param low
    *   Low end of the ratio, from both intervals
    * @param high
    *   High end of the ratio, from both intervals
    * @param noisePct
    *   Margin within which a change counts as noise
    */
  final case class Compared(
      ratio: Double,
      low: Double,
      high: Double,
      against: Against,
      noisePct: Double,
      verdict: Verdict,
  ) extends Change

  /** Not compared, the history having started over for `reason`. */
  final case class Restarted(reason: String) extends Change

  /** Not compared with the named baseline, for `reason`. */
  final case class Incomparable(baseline: String, reason: String) extends Change

  /** What a result was compared with. */
  sealed trait Against

  /** The median of the last `count` runs. */
  final case class Runs(count: Int) extends Against

  /** The baseline kept under `name`. */
  final case class Named(name: String) extends Against

  sealed abstract class Verdict(val word: String)

  object Verdict {

    /** Slower beyond the noise margin, interval and all. */
    case object Slower extends Verdict("slower")

    /** Faster beyond the noise margin, interval and all. */
    case object Faster extends Verdict("faster")

    /** Within the noise margin. */
    case object Same extends Verdict("no change")

    /** Beyond the noise margin, but with an interval reaching back into it. */
    case object Uncertain extends Verdict("uncertain")
  }

  implicit val pointRW: ReadWriter[Point] = macroRW
  implicit val trackRW: ReadWriter[Track] = {
    import Results._
    macroRW
  }
  implicit val storeRW: ReadWriter[Store] = macroRW

  def write(store: Store): String = upickle.default.write(store, indent = 2)

  def read(text: String): Store = upickle.default.read[Store](text)

  /** How `result` compares with its history, if it has one to compare with.
    *
    * @param floorPct
    *   The noise margin, before a benchmark's own spread widens it
    */
  def compare(
      store: Store,
      environment: Results.Environment,
      result: Results.Benchmark,
      floorPct: Double,
  ): Option[Change] =
    for {
      track <- store.track(result.name)
      estimate <- result.estimate
      change <- incomparable(track, environment, result.settings) match {
        case Some(reason) => Some(Restarted(reason))
        case None if track.points.isEmpty || estimate.ns <= 0.0 => None
        case None =>
          val against = Runs(track.points.length)
          Some(compared(track.points, estimate, settled = result.unsettled.isEmpty, floorPct, against))
      }
    } yield change

  /** How `result` compares with the baseline kept as `name`, if that baseline
    * has the benchmark. A baseline taken on something else or with other
    * settings is not compared with, and says why.
    */
  def compareWith(
      name: String,
      baseline: Store,
      environment: Results.Environment,
      result: Results.Benchmark,
      floorPct: Double,
  ): Option[Change] =
    for {
      track <- baseline.track(result.name)
      estimate <- result.estimate
      change <- incomparable(track, environment, result.settings) match {
        case Some(reason) => Some(Incomparable(name, reason))
        case None if track.points.isEmpty || estimate.ns <= 0.0 => None
        case None => Some(compared(track.points, estimate, settled = result.unsettled.isEmpty, floorPct, Named(name)))
      }
    } yield change

  /** The history with this run's successful results added, each starting its
    * benchmark's history over when it ran on something else or with other
    * settings. Failures and benchmarks this run left out keep what they had.
    */
  def update(
      store: Store,
      environment: Results.Environment,
      results: Seq[Results.Benchmark],
      atMs: Long,
      keep: Int = kept,
  ): Store = {
    val measured = results.flatMap(result => result.estimate.filter(_ => result.status == "ok").map(result -> _))
    val updated = measured.map { case (result, estimate) =>
      val point = Point(estimate.ns, estimate.lowNs, estimate.highNs, atMs)
      val earlier = store
        .track(result.name)
        .filter(incomparable(_, environment, result.settings).isEmpty)
        .map(_.points)
        .getOrElse(Nil)

      Track(result.name, environment, result.settings, (earlier :+ point).takeRight(keep))
    }
    val names = updated.map(_.name).toSet

    Store(schema, store.tracks.filterNot(track => names.contains(track.name)) ++ updated)
  }

  /** Why a run cannot be compared with a history, if it cannot. Only what
    * changes a result is checked: the host's name for its system and processor
    * is left out.
    */
  private def incomparable(
      track: Track,
      environment: Results.Environment,
      settings: Results.Settings,
  ): Option[String] = {
    val before = track.environment
    val runtime = (before.runtime.keySet ++ environment.runtime.keySet).toList.sorted
      .filter(key => before.runtime.get(key) != environment.runtime.get(key))

    if (before.platform != environment.platform) Some("platform changed")
    else if (runtime.nonEmpty) Some("runtime changed: " + runtime.mkString(", "))
    else if (before.cores != environment.cores) Some("core count changed")
    else if (before.warnings != environment.warnings) Some("build mode changed")
    else if (track.settings != settings) Some("settings changed")
    else None
  }

  private def compared(
      points: Seq[Point],
      estimate: Results.Estimate,
      settled: Boolean,
      floorPct: Double,
      against: Against,
  ): Compared = {
    val baseline = median(points.map(_.ns))
    val noisePct = math.max(floorPct, spreadPct(points.map(_.ns)))
    val margin = noisePct / 100.0
    val ratio = estimate.ns / baseline
    // As uncertain as the earlier runs were themselves, which counts the most
    // when there are only one or two of them
    val baselineHalfWidth = median(points.map(point => (point.highNs - point.lowNs) / 2.0 / point.ns))
    // This run's interval, which already stops at zero, against the far end of
    // the baseline's
    val low = estimate.lowNs / (baseline * (1.0 + baselineHalfWidth))
    val high = estimate.highNs / (baseline * math.max(1.0 - baselineHalfWidth, 1e-9))

    val verdict =
      if (math.abs(ratio - 1.0) <= margin) Verdict.Same
      // A result too scattered to be taken at face value calls no change
      else if (!settled) Verdict.Uncertain
      else if (low > 1.0 + margin) Verdict.Slower
      else if (high < 1.0 - margin) Verdict.Faster
      else Verdict.Uncertain

    Compared(ratio, low, high, against, noisePct, verdict)
  }

  /** How far a benchmark wanders from run to run, in percent: three robust
    * standard deviations, from the median absolute deviation, so that a single
    * odd run does not widen it. Nothing until enough runs are kept.
    */
  private def spreadPct(values: Seq[Double]): Double =
    if (values.length < spreadRuns) 0.0
    else {
      val middle = median(values)
      val deviation = median(values.map(value => math.abs(value - middle)))
      if (middle <= 0.0) 0.0 else 3.0 * 1.4826 * deviation / middle * 100.0
    }

  private def median(values: Seq[Double]): Double = {
    val sorted = values.sorted
    val n = sorted.length
    if (n % 2 == 1) sorted(n / 2) else (sorted(n / 2 - 1) + sorted(n / 2)) / 2.0
  }

  /** The history at `path`, empty if there is none yet. */
  def load(path: String): Try[Store] = loadExisting(path).map(_.getOrElse(Store.empty))

  /** What is kept at `path`, or nothing if nothing is. */
  def loadExisting(path: String): Try[Option[Store]] = Try(Platform.readFile(path).map(read))

  /** Whether a baseline may be named so: a file name, and nothing more. */
  def validName(name: String): Boolean =
    name.nonEmpty && !name.startsWith(".") && name.forall(char => char.isLetterOrDigit || "._-".contains(char))
}
