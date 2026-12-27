package sbench

import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.duration.DurationInt
import scala.concurrent.duration.FiniteDuration

import scala.scalanative.meta.LinktimeInfo

private[sbench] object Platform {

  final val name = "native"

  def env(key: String): Option[String] = sys.env.get(key)

  /** Whether more than one thread can run here, which needs the build to have
    * enabled multithreading.
    */
  val supportsThreads: Boolean = LinktimeInfo.isMultithreadingEnabled

  /** Hardware threads available. */
  val cores: Int = Runtime.getRuntime.availableProcessors()

  /** Run `count` workers concurrently, returning once all have finished, and
    * throwing what the first of them to fail threw.
    */
  def runWorkers(count: Int)(worker: Int => Unit): Unit =
    if (!LinktimeInfo.isMultithreadingEnabled) {
      if (count == 1) worker(0)
      else throw new UnsupportedOperationException("this build runs a single thread")
    } else {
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

  /** Fill caches and train branch predictors. */
  val warmup: FiniteDuration = 250.millis

  /** Why this build would not measure what it ships, if it would not: a debug
    * build skips optimization altogether.
    */
  val buildWarning: Option[String] =
    if (LinktimeInfo.releaseMode) None
    else Some("built in debug mode, so results do not reflect production code: build in a release mode")

  /** What runs the code, for results to be told apart by: how it was built. */
  def runtime: Seq[(String, String)] = Seq(
    "gc" -> LinktimeInfo.garbageCollector,
    "release" -> LinktimeInfo.releaseMode.toString,
    "multithreading" -> LinktimeInfo.isMultithreadingEnabled.toString,
  )

  /** Operating system the platform reports, if it does. */
  def os: Option[String] = Option(System.getProperty("os.name"))

  /** Processor architecture the platform reports, if it does. */
  def arch: Option[String] = Option(System.getProperty("os.arch"))

  /** The text of the file at `path`, or nothing if there is no such file. */
  def readFile(path: String): Option[String] = {
    val file = java.nio.file.Paths.get(path)
    if (!java.nio.file.Files.exists(file)) None
    else Some(new String(java.nio.file.Files.readAllBytes(file), java.nio.charset.StandardCharsets.UTF_8))
  }

  /** Write `text` to the file at `path`, creating the directories it needs. */
  def writeFile(path: String, text: String): Unit = {
    val file = java.nio.file.Paths.get(path).toAbsolutePath
    Option(file.getParent).foreach(java.nio.file.Files.createDirectories(_))
    java.nio.file.Files.write(file, text.getBytes(java.nio.charset.StandardCharsets.UTF_8))
    ()
  }
}
