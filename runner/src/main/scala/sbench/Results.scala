package sbench

import scala.util.Failure
import scala.util.Success
import scala.util.Try

import upickle.default.ReadWriter
import upickle.default.macroRW
import upickle.implicits.serializeDefaults

/** Results of a run as `--json` writes them, read back by the same classes.
  *
  * Field names are the file format: renaming one changes it, and a field added
  * later needs a default for files written before it to still read.
  */
private[sbench] object Results {

  /** Version of the format, raised whenever a change would misread old files.
    */
  final val schema = 1

  /** A whole run. */
  @serializeDefaults(true)
  final case class Run(
      sbench: Int,
      version: String,
      startedAtMs: Long,
      environment: Environment,
      filter: Seq[String],
      benchmarks: Seq[Benchmark],
      unloaded: Seq[Unloaded],
      summary: Summary,
  )

  /** What the run ran on, to tell whether two runs compare. */
  @serializeDefaults(true)
  final case class Environment(
      platform: String,
      os: Option[String],
      arch: Option[String],
      cores: Int,
      runtime: Map[String, String],
      warnings: Seq[String],
  )

  /** One benchmark, measured or failed.
    *
    * @param status
    *   `ok`, `failed` when a check did not hold, or `error` when it threw
    */
  @serializeDefaults(true)
  final case class Benchmark(
      name: String,
      suite: String,
      status: String,
      error: Option[Error],
      settings: Settings,
      estimate: Option[Estimate],
      fit: Option[Fit],
      stats: Option[Stats],
      outliers: Option[Outliers],
      throughput: Option[Throughput],
      unsettled: Seq[String],
      samples: Seq[(Long, Long)],
  )

  /** What a benchmark was configured with. */
  @serializeDefaults(true)
  final case class Settings(warmupNs: Long, samples: Int, threads: Int, batch: Batch, work: Work)

  /** How invocations were batched: `timed` and `ramped` by sample time, `fixed`
    * by size.
    */
  @serializeDefaults(true)
  final case class Batch(kind: String, sampleTimeNs: Option[Long], size: Option[Int])

  /** What one invocation does: `invocation` alone, or a count of `ops` or
    * `bytes`.
    */
  @serializeDefaults(true)
  final case class Work(kind: String, count: Long)

  /** The headline estimate and its interval.
    *
    * @param method
    *   `slope` when a line was fitted to samples of varying size, `mean`
    *   otherwise
    */
  @serializeDefaults(true)
  final case class Estimate(ns: Double, lowNs: Double, highNs: Double, confidence: Double, method: String)

  /** The fitted line, when there was one. */
  @serializeDefaults(true)
  final case class Fit(overheadNs: Double, rSquared: Double)

  /** Spread of the per-invocation times of every sample. */
  @serializeDefaults(true)
  final case class Stats(
      meanNs: Double,
      medianNs: Double,
      minNs: Double,
      maxNs: Double,
      stdDevNs: Double,
      relStdDevPct: Double,
  )

  @serializeDefaults(true)
  final case class Outliers(lowSevere: Int, lowMild: Int, highMild: Int, highSevere: Int)

  /** Work per second, with the interval it follows from the estimate's.
    *
    * @param unit
    *   `ops/s` or `B/s`
    */
  @serializeDefaults(true)
  final case class Throughput(
      perSecond: Double,
      lowPerSecond: Option[Double],
      highPerSecond: Option[Double],
      unit: String,
  )

  /** What was thrown, as a class name and its message. */
  @serializeDefaults(true)
  final case class Error(`type`: String, message: Option[String])

  /** A suite that could not be loaded. */
  @serializeDefaults(true)
  final case class Unloaded(suite: String, error: Error)

  @serializeDefaults(true)
  final case class Summary(total: Int, failed: Int, unloaded: Int)

  /** What one runner recorded, as a host gathering several parts of a run puts
    * them back together.
    */
  final case class Part(benchmarks: Vector[Benchmark], unloaded: Vector[Unloaded]) {
    def ++(other: Part): Part = Part(benchmarks ++ other.benchmarks, unloaded ++ other.unloaded)

    def tally: Runner.Tally = Runner.Tally(benchmarks.length, benchmarks.count(_.status != "ok"), unloaded.length)
  }

  object Part {

    /** Nothing recorded, which is what a host that gathered nothing adds. */
    val none: Part = Part(Vector.empty, Vector.empty)
  }

  implicit val errorRW: ReadWriter[Error] = macroRW
  implicit val batchRW: ReadWriter[Batch] = macroRW
  implicit val workRW: ReadWriter[Work] = macroRW
  implicit val settingsRW: ReadWriter[Settings] = macroRW
  implicit val estimateRW: ReadWriter[Estimate] = macroRW
  implicit val fitRW: ReadWriter[Fit] = macroRW
  implicit val statsRW: ReadWriter[Stats] = macroRW
  implicit val outliersRW: ReadWriter[Outliers] = macroRW
  implicit val throughputRW: ReadWriter[Throughput] = macroRW
  implicit val benchmarkRW: ReadWriter[Benchmark] = macroRW
  implicit val unloadedRW: ReadWriter[Unloaded] = macroRW
  implicit val environmentRW: ReadWriter[Environment] = macroRW
  implicit val summaryRW: ReadWriter[Summary] = macroRW
  implicit val runRW: ReadWriter[Run] = macroRW
  implicit val partRW: ReadWriter[Part] = macroRW

  def write(run: Run): String = upickle.default.write(run, indent = 2)

  def read(text: String): Run = upickle.default.read[Run](text)

  /** A part as a worker sends it to the runner summing the run up. */
  def encode(part: Part): String = upickle.default.write(part)

  /** A part as the runner summing a run up reads it, where anything it cannot
    * read counts for nothing.
    */
  def decode(message: String): Part = Try(upickle.default.read[Part](message)).getOrElse(Part.none)

  /** A benchmark as measured, named as the report names it. */
  def benchmark(name: String, suite: String, opts: Bench.Options, result: Try[Bench.Result]): Benchmark = {
    val base = Benchmark(name, suite, "ok", None, settings(opts), None, None, None, None, None, Nil, Nil)

    result match {
      case Failure(error: Input.VerificationFailed) => base.copy(status = "failed", error = Some(errorOf(error)))
      case Failure(error) => base.copy(status = "error", error = Some(errorOf(error)))
      case Success(measured) =>
        val outliers = measured.outliers
        base.copy(
          estimate = Some(
            Estimate(
              measured.estimateNs,
              measured.lowNs,
              measured.highNs,
              confidence = 0.95,
              method = if (measured.overheadNs.isDefined) "slope" else "mean",
            )
          ),
          fit = for {
            overhead <- measured.overheadNs
            r2 <- measured.rSquared
          } yield Fit(overhead, r2),
          stats = Some(
            Stats(
              measured.meanNs,
              measured.medianNs,
              measured.minNs,
              measured.maxNs,
              measured.stdDevNs,
              measured.relStdDevPct,
            )
          ),
          outliers = Some(Outliers(outliers.lowSevere, outliers.lowMild, outliers.highMild, outliers.highSevere)),
          throughput = throughput(measured),
          unsettled = Reporter.unsettledBy(measured),
          samples = measured.samples.map(sample => (sample.iterations, sample.elapsedNs)),
        )
    }
  }

  /** A suite that could not be loaded, by the name the host knows it by. */
  def unloaded(suite: String, error: Throwable): Unloaded = Unloaded(suite, errorOf(error))

  /** The whole run, out of every part recorded for it. */
  def run(startedAtMs: Long, filter: Seq[String], part: Part): Run = {
    val tally = part.tally
    Run(
      sbench = schema,
      version = BuildInfo.version,
      startedAtMs = startedAtMs,
      environment = environment(),
      filter = filter,
      benchmarks = part.benchmarks,
      unloaded = part.unloaded,
      summary = Summary(tally.total, tally.failed, tally.unloaded),
    )
  }

  /** What this process runs on. */
  def environment(): Environment =
    Environment(
      Platform.name,
      Platform.os,
      Platform.arch,
      Platform.cores,
      Platform.runtime.toMap,
      Platform.buildWarning.toList,
    )

  private def settings(opts: Bench.Options): Settings =
    Settings(
      opts.warmup.toNanos,
      opts.samples,
      opts.threads,
      opts.batch match {
        case Bench.Batch.Timed(sampleTime) => Batch("timed", Some(sampleTime.toNanos), None)
        case Bench.Batch.Ramped(sampleTime) => Batch("ramped", Some(sampleTime.toNanos), None)
        case Bench.Batch.Fixed(size) => Batch("fixed", None, Some(size))
      },
      opts.work match {
        case Bench.Work.One => Work("invocation", 1)
        case Bench.Work.Ops(count) => Work("ops", count)
        case Bench.Work.Bytes(count) => Work("bytes", count)
      },
    )

  private def throughput(measured: Bench.Result): Option[Throughput] = {
    val unit = measured.work match {
      case Bench.Work.One => None
      case Bench.Work.Ops(_) => Some("ops/s")
      case Bench.Work.Bytes(_) => Some("B/s")
    }

    // The slowest time is the lowest throughput, so the bounds swap over
    for {
      unit <- unit
      perSecond <- measured.throughput
    } yield Throughput(perSecond, measured.throughputAt(measured.highNs), measured.throughputAt(measured.lowNs), unit)
  }

  private def errorOf(error: Throwable): Error = Error(error.getClass.getName, Option(error.getMessage))
}
