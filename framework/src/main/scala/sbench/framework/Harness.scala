package sbench.framework

import scala.util.Failure
import scala.util.Try

import org.portablescala.reflect.Reflect
import sbench.Bench
import sbench.Input
import sbench.Options
import sbench.Runner
import sbench.Suite
import sbt.testing.Event
import sbt.testing.EventHandler
import sbt.testing.Fingerprint
import sbt.testing.Logger
import sbt.testing.OptionalThrowable
import sbt.testing.Selector
import sbt.testing.Status
import sbt.testing.SubclassFingerprint
import sbt.testing.TaskDef
import sbt.testing.TestSelector

/** What a host is to look for on its own, to hand over to [[Framework]]. */
private[framework] final class SuiteFingerprint(module: Boolean) extends SubclassFingerprint {
  def superclassName(): String = "sbench.Suite"
  def isModule(): Boolean = module
  def requireNoArgConstructor(): Boolean = true
}

/** One measured benchmark, as a host is told of it. */
private[framework] final class BenchEvent(task: TaskDef, name: String, outcome: Status, error: OptionalThrowable)
    extends Event {
  def fullyQualifiedName(): String = task.fullyQualifiedName()
  def fingerprint(): Fingerprint = task.fingerprint()
  def selector(): Selector = new TestSelector(name)
  def status(): Status = outcome
  def throwable(): OptionalThrowable = error

  // Wall clock time of one benchmark is not what a benchmark measures, and a
  // host asking for it is only filling a column of its own.
  def duration(): Long = -1L
}

/** A run of benchmarks a host asks for one suite at a time.
  *
  * A host may take the run apart across several processes, measuring in workers
  * and summing up in the one that asked.
  */
private[framework] final class Harness(
    val args: Array[String],
    loader: ClassLoader,
    report: Option[String => Unit] = None,
) {

  private val asked: Either[String, Options] = Options.parse(args)

  /** Whoever is listening to the run, which is nobody until one asks. */
  private var listening: Array[Logger] = Array.empty

  /** Where report lines go, which is to whoever is listening at the time. */
  private val sink: String => Unit = line => listening.foreach(_.info(line))

  private var runner: Option[Runner] = None

  private var found: Map[String, Suite] = Map.empty

  private var spoken = false

  /** What workers reported measuring, which is nothing in a sole runner. */
  private var gathered: Runner.Tally = Runner.Tally.none

  /** Take on every suite a host has found, so that one runner measures them
    * all, laid out and summed up as the single run it is.
    */
  def plan(taskDefs: Array[TaskDef]): Unit = synchronized {
    val loaded = taskDefs.toSeq.flatMap(task => load(task).map(suite => task.fullyQualifiedName() -> suite))

    found ++= loaded

    for (options <- asked.toOption if runner.isEmpty)
      runner = Some(new Runner(loaded.map(_._2), options, sink))
  }

  /** Measure one suite, reporting as it goes and telling the host of each
    * benchmark, where a suite the options left out measures nothing.
    */
  def measure(task: TaskDef, handler: EventHandler, loggers: Array[Logger]): Unit = synchronized {
    listening = loggers

    asked match {
      case Left(text) => once(text)
      case Right(options) =>
        // A host may hand over a suite it never planned for, as one taken
        // apart and put back together to be sent elsewhere is.
        found.get(task.fullyQualifiedName()).orElse(load(task)) match {
          case None => once("sbench cannot load suite " + task.fullyQualifiedName())
          case Some(suite) =>
            val driver = runner.getOrElse(new Runner(Seq(suite), options, sink))

            if (runner.isEmpty) runner = Some(driver)

            driver.measure(suite).foreach { case (name, result) =>
              handler.handle(Harness.event(task, name, result))
            }
        }
    }
  }

  /** What the whole run amounted to, for a host to put last, or nothing at all
    * when it was never a run to begin with.
    */
  def summary(): String = synchronized {
    report match {
      case Some(send) =>
        runner.foreach(driver => send(Harness.encode(driver.tally)))
        ""
      case None => runner.fold("")(_.summary(gathered))
    }
  }

  /** Tell whoever listened to the run what it amounted to, for a host that
    * would drop a summary handed back to it.
    */
  def announce(): Unit = synchronized {
    val text = summary()

    if (text.nonEmpty) sink(text)
  }

  /** Take on what a worker reported measuring. */
  def gather(message: String): Unit = synchronized {
    gathered = gathered ++ Harness.decode(message)
  }

  /** The suite a host named, however it happens to be declared. */
  private def load(task: TaskDef): Option[Suite] = {
    val name = task.fullyQualifiedName()

    Try(
      Reflect
        .lookupLoadableModuleClass(name + "$", loader)
        .map(_.loadModule())
        .orElse(Reflect.lookupInstantiatableClass(name, loader).map(_.newInstance()))
        .collect { case suite: Suite => suite }
    ).toOption.flatten
  }

  /** Say something that holds for the whole run exactly once. */
  private def once(text: String): Unit =
    if (!spoken) {
      spoken = true
      sink(text)
    }
}

private[framework] object Harness {

  /** A tally as a worker sends it, which is two counts and nothing else. */
  private def encode(tally: Runner.Tally): String = s"${tally.total} ${tally.failed}"

  /** A tally as the runner that gathers it reads it back, where anything but
    * the two counts it sent counts for nothing.
    */
  private def decode(message: String): Runner.Tally =
    message.split(' ') match {
      case Array(total, failed) =>
        Try(Runner.Tally(total.toInt, failed.toInt)).getOrElse(Runner.Tally.none)
      case _ => Runner.Tally.none
    }

  /** How a measured benchmark reads to a host. */
  private def event(task: TaskDef, name: String, result: Try[Bench.Result]): Event =
    result match {
      case Failure(error: Input.VerificationFailed) =>
        new BenchEvent(task, name, Status.Failure, new OptionalThrowable(error))
      case Failure(error) => new BenchEvent(task, name, Status.Error, new OptionalThrowable(error))
      case _ => new BenchEvent(task, name, Status.Success, new OptionalThrowable)
    }
}
