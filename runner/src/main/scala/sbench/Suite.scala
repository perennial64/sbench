package sbench

import scala.collection.mutable.ListBuffer
import scala.concurrent.duration.FiniteDuration
import scala.util.Try
import org.portablescala.reflect.annotation.EnableReflectiveInstantiation

@EnableReflectiveInstantiation
trait Suite {

  private final class Entry[L <: Input.Lvl, A](val name: String, chain: Input[L, A], val opts: Bench.Options) {
    def run(): Bench.Result = Bench.bench(chain, opts)
  }

  private val benches = ListBuffer.empty[Entry[_, _]]

  private var collecting = false

  /** Name to group this suite's benchmarks under in reports.
    *
    * Defaults to be derived from suite's class name.
    */
  def label: String = Suite.labelOf(this)

  /** Append a benchmark for this suite to run.
    *
    * @param name
    *   Name to display in report and filter against
    * @param opts
    *   Manually specified benchmark options
    */
  protected final def bench[L <: Input.Lvl, A](name: String, opts: Bench.Options)(chain: Input[L, A]): Unit = {
    require(!collecting, s"cannot register $name: this suite is already collecting")
    require(!benches.exists(_.name == name), s"duplicate benchmark name: $name")
    benches += new Entry(name, chain, opts)
  }

  /** Append a benchmark for this suite to run.
    *
    * @param name
    *   Name to display in report and filter against
    * @param warmup
    *   Time for which bench body would rerun until being considered warmed up
    *   (JIT, branch predictors) and timed
    * @param samples
    *   How many timed samples to keep, which the estimate and its interval are
    *   drawn from
    * @param threads
    *   How many threads run the body at once, for bodies whose behaviour under
    *   contention is the point
    * @param batch
    *   Which batching strategy to use
    * @param work
    *   How to measure throughput, if desired
    */
  protected final def bench[L <: Input.Lvl, A](
      name: String,
      warmup: FiniteDuration = Bench.Defaults.warmup,
      samples: Int = Bench.Defaults.samples,
      threads: Int = Bench.Defaults.threads,
      batch: Bench.Batch = Bench.Defaults.batch,
      work: Bench.Work = Bench.Defaults.work,
  )(chain: Input[L, A]): Unit =
    bench(name, Bench.Options(warmup, samples, threads, batch, work))(chain)

  /** Names of every registered benchmark, in registration order. */
  private[sbench] final def names: Vector[String] = benches.toVector.map(_.name)

  /** What a benchmark of this suite is configured with. */
  private[sbench] final def optionsOf(name: String): Bench.Options =
    benches.find(_.name == name).map(_.opts).getOrElse(Bench.Options())

  /** Freeze bench registration for this suite and construct lazy iterator over
    * benchmark results.
    *
    * @param filter
    *   Name filter to use
    */
  private[sbench] final def collect(filter: String => Boolean = _ => true): Iterator[(String, Try[Bench.Result])] = {
    collecting = true

    benches.toVector.iterator
      .filter(e => filter(e.name))
      .map(e => (e.name, Attempt(e.run())))
  }
}

object Suite {

  /** Simple name of a suite's class. */
  private def labelOf(suite: Suite): String = {
    val fqcn = suite.getClass.getName.stripSuffix("$")
    val simple = fqcn.substring(math.max(fqcn.lastIndexOf('.'), fqcn.lastIndexOf('$')) + 1)

    if (simple.nonEmpty && !simple.forall(_.isDigit)) simple
    else fqcn
  }
}
