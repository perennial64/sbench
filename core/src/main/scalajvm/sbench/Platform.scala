package sbench

import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.duration.DurationInt
import scala.concurrent.duration.FiniteDuration

private[sbench] object Platform {

  final val name = "jvm"

  def env(key: String): Option[String] = sys.env.get(key)

  /** Whether more than one thread can run here. */
  val supportsThreads: Boolean = true

  /** Hardware threads available.
    */
  val cores: Int = Runtime.getRuntime.availableProcessors()

  /** Run `count` workers concurrently, returning once all have finished, and
    * throwing what the first of them to fail threw.
    */
  def runWorkers(count: Int)(worker: Int => Unit): Unit = {
    val failure = new AtomicReference[Throwable]()
    val threads = Array.tabulate(count) { index =>
      new Thread(
        new Runnable {
          // Left to the thread, a failure would be printed and lost, and the
          // caller would go on as if the worker had finished
          def run(): Unit =
            try worker(index)
            catch { case error: Throwable => failure.compareAndSet(null, error); () }
        },
        "sbench-" + index,
      )
    }
    threads.foreach(_.start())
    threads.foreach(_.join())
    Option(failure.get()).foreach(error => throw error)
  }

  /** HotSpot climbs the interpreter, then C1, then C2, and only inlines once a
    * call site is hot.
    */
  val warmup: FiniteDuration = 3.seconds

  /** Why this build would not measure what it ships, if it would not. Nothing
    * on the JVM, whose JIT compiles the same bytecode however it was built.
    */
  val buildWarning: Option[String] = None
}
