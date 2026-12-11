package sbench.framework

import sbt.testing.EventHandler
import sbt.testing.Fingerprint
import sbt.testing.Logger
import sbt.testing.Task
import sbt.testing.TaskDef

/** How sbt comes to run benchmark suites on JS. */
final class Framework extends sbt.testing.Framework {
  def name(): String = "sbench"

  def fingerprints(): Array[Fingerprint] = Array(new SuiteFingerprint(true), new SuiteFingerprint(false))

  def runner(args: Array[String], remoteArgs: Array[String], loader: ClassLoader): sbt.testing.Runner =
    new SbtRunner(new Harness(args, loader), remoteArgs)

  // A worker measures what it is handed and reports the tally back, since only
  // the runner that was asked for the run sums it up.
  def slaveRunner(
      args: Array[String],
      remoteArgs: Array[String],
      loader: ClassLoader,
      send: String => Unit,
  ): sbt.testing.Runner =
    new SbtRunner(new Harness(args, loader, Some(send)), remoteArgs)
}

private final class SbtRunner(harness: Harness, remote: Array[String]) extends sbt.testing.Runner {
  def args: Array[String] = harness.args
  def remoteArgs(): Array[String] = remote
  def tasks(taskDefs: Array[TaskDef]): Array[Task] = {
    harness.plan(taskDefs)
    taskDefs.map(task => new SbtTask(harness, task): Task)
  }
  def done(): String = harness.summary()

  // What a worker reports measuring, which needs no answer.
  def receiveMessage(msg: String): Option[String] = {
    harness.gather(msg)
    None
  }

  def serializeTask(task: Task, serializer: TaskDef => String): String = serializer(task.taskDef())

  def deserializeTask(task: String, deserializer: String => TaskDef): Task =
    new SbtTask(harness, deserializer(task))
}

private final class SbtTask(harness: Harness, task: TaskDef) extends Task {
  def tags(): Array[String] = Array.empty
  def taskDef(): TaskDef = task

  def execute(handler: EventHandler, loggers: Array[Logger]): Array[Task] = {
    harness.measure(task, handler, loggers)
    Array.empty
  }

  // Nothing of a benchmark is asynchronous, so the continuation is called with
  // what the host would otherwise have been returned.
  def execute(handler: EventHandler, loggers: Array[Logger], continuation: Array[Task] => Unit): Unit =
    continuation(execute(handler, loggers))
}
