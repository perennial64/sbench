package sbench.framework

import scala.collection.mutable
import scala.concurrent.duration.DurationInt

import sbench.Bench
import sbench.Input
import sbench.Suite
import sbt.testing.Event
import sbt.testing.EventHandler
import sbt.testing.Logger
import sbt.testing.SuiteSelector
import sbt.testing.TaskDef

class FrameworkSuite extends munit.FunSuite {

  test("the summary reaches the run's loggers, since a forked sbt drops what done returns") {
    val framework = new Framework
    val runner = framework.runner(Array("--compact"), Array.empty, getClass.getClassLoader)
    val task = new TaskDef(
      "sbench.framework.Tiny",
      framework.fingerprints().head,
      false,
      Array(new SuiteSelector),
    )
    val logged = mutable.Buffer.empty[String]
    val logger = new Logger {
      def ansiCodesSupported(): Boolean = false
      def error(msg: String): Unit = logged += msg
      def warn(msg: String): Unit = logged += msg
      def info(msg: String): Unit = logged += msg
      def debug(msg: String): Unit = ()
      def trace(t: Throwable): Unit = ()
    }
    val handler = new EventHandler { def handle(event: Event): Unit = () }

    runner.tasks(Array(task)).foreach(_.execute(handler, Array(logger)))

    assertEquals(runner.done(), "")
    assertEquals(logged.last, "1 benchmark")
  }
}

object Tiny extends Suite {
  bench("adds", warmup = 0.millis, samples = 2, batch = Bench.Batch.Fixed(1)) {
    for (seed <- Input.perTrial(1)) yield seed + 1
  }
}
