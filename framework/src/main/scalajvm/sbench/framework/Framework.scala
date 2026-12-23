package sbench.framework

import sbt.testing.EventHandler
import sbt.testing.Fingerprint
import sbt.testing.Logger
import sbt.testing.Task
import sbt.testing.TaskDef

/** How sbt comes to run benchmark suites on JVM. */
final class Framework extends sbt.testing.Framework {
  def name(): String = "sbench"

  def fingerprints(): Array[Fingerprint] = Array(new SuiteFingerprint(true), new SuiteFingerprint(false))

  def runner(args: Array[String], remoteArgs: Array[String], loader: ClassLoader): sbt.testing.Runner =
    new SbtRunner(new Harness(args, loader), remoteArgs)
}

private final class SbtRunner(harness: Harness, remote: Array[String]) extends sbt.testing.Runner {
  def args(): Array[String] = harness.args
  def remoteArgs(): Array[String] = remote
  def tasks(taskDefs: Array[TaskDef]): Array[Task] = {
    harness.plan(taskDefs)
    taskDefs.map(task => new SbtTask(harness, task): Task)
  }

  // sbt drops what `done` returns when tests are forked, which benchmarks are
  // (https://github.com/sbt/sbt/issues/3510), so the summary goes to the run's
  // loggers like every other report line, which a forked run still has then.
  def done(): String = {
    harness.announce()
    ""
  }
}

private final class SbtTask(harness: Harness, task: TaskDef) extends Task {
  def tags(): Array[String] = Array.empty
  def taskDef(): TaskDef = task

  def execute(handler: EventHandler, loggers: Array[Logger]): Array[Task] = {
    harness.measure(task, handler, loggers)
    Array.empty
  }
}
