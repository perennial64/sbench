package sbench.framework

import scala.collection.mutable
import scala.concurrent.duration.DurationInt

import sbench.Bench
import sbench.Input
import sbench.Suite
import sbt.testing.Event
import sbt.testing.EventHandler
import sbt.testing.Logger
import sbt.testing.Status
import sbt.testing.SuiteSelector
import sbt.testing.TaskDef
import sbt.testing.TestSelector

class LoadingSuite extends munit.FunSuite {
  import LoadingSuite.Seen

  private def run(suites: String*): Seen = runWith(Array("--compact", "--no-color", "-f", "FineObject.*"), suites: _*)

  private def runWith(args: Array[String], suites: String*): Seen = {
    val framework = new Framework
    val fingerprints = framework.fingerprints()
    val runner = framework.runner(args, Array.empty, TestLoader())
    val tasks = suites.map(name =>
      new TaskDef(
        name,
        fingerprints.find(_.asInstanceOf[SuiteFingerprint].isModule() == name.endsWith("Object")).get,
        false,
        Array(new SuiteSelector),
      )
    )
    val logged = mutable.Buffer.empty[String]
    val events = mutable.Buffer.empty[Event]
    val logger = new Logger {
      def ansiCodesSupported(): Boolean = false
      def error(msg: String): Unit = logged += msg
      def warn(msg: String): Unit = logged += msg
      def info(msg: String): Unit = logged += msg
      def debug(msg: String): Unit = ()
      def trace(t: Throwable): Unit = ()
    }
    val handler = new EventHandler { def handle(event: Event): Unit = events += event }

    runner.tasks(tasks.toArray).foreach(_.execute(handler, Array(logger)))

    // A forked JVM drops what done returns, so there the summary is logged.
    val done = runner.done()
    val shown = logged.filterNot(_.startsWith("warning: ")).toList

    Seen(shown, events.toList, if (done.nonEmpty) done else shown.lastOption.getOrElse(""))
  }

  private def failure(seen: Seen, suite: String): Event = {
    val failed = seen.events.filter(_.fullyQualifiedName() == suite)
    assertEquals(failed.map(_.status()), List(Status.Error))
    assert(failed.head.selector().isInstanceOf[SuiteSelector], failed.head.selector())
    failed.head
  }

  test("an object that throws while built is reported with what it threw, and the rest run") {
    val seen = run("sbench.framework.FineObject", "sbench.framework.BrokenObject")
    val event = failure(seen, "sbench.framework.BrokenObject")

    assertEquals(event.throwable().get().getMessage, "requirement failed: duplicate benchmark name: twice")
    assert(
      seen.logged.contains(
        "sbench.framework.BrokenObject  cannot load: requirement failed: duplicate benchmark name: twice"
      ),
      seen.logged,
    )
    assertEquals(
      seen.events.filter(_.fullyQualifiedName() == "sbench.framework.FineObject").map(_.selector()).collect {
        case selector: TestSelector => selector.testName()
      },
      List("FineObject.adds"),
    )
    assertEquals(seen.summary, "1 benchmark, 1 suite not loaded")
  }

  test("a class whose constructor throws is reported with what it threw") {
    val seen = run("sbench.framework.BrokenClass")
    val event = failure(seen, "sbench.framework.BrokenClass")

    assertEquals(event.throwable().get().getMessage, "no state to bench")
    assertEquals(seen.summary, "0 benchmarks, 1 suite not loaded")
  }

  test("a misspelled option fails the run once, saying why") {
    val seen = runWith(Array("--compcat"), "sbench.framework.FineObject", "sbench.framework.FineObject")

    assertEquals(seen.events.map(_.status()), List(Status.Error))
    assert(seen.logged.exists(_.contains("--compcat")), seen.logged)
  }

  test("help is shown, and is no failure") {
    val seen = runWith(Array("--help"), "sbench.framework.FineObject")

    assertEquals(seen.events, Nil)
    assert(seen.logged.exists(_.contains("--no-color")), seen.logged)
  }

  test("a name that is no suite is reported as such") {
    val seen = run("sbench.framework.NotASuiteObject")
    val event = failure(seen, "sbench.framework.NotASuiteObject")

    assertEquals(event.throwable().get().getMessage, "not an sbench suite")
  }
}

object LoadingSuite {

  /** What a host sees of a run. */
  private final case class Seen(logged: Seq[String], events: Seq[Event], summary: String)
}

object FineObject extends Suite {
  bench("adds", warmup = 0.millis, samples = 2, batch = Bench.Batch.Fixed(1)) {
    for (seed <- Input.perTrial(1)) yield seed + 1
  }
}

/** A parameter left out of a name, as a loop registering benchmarks might. */
object BrokenObject extends Suite {
  for (seed <- Seq(1, 2))
    bench("twice", warmup = 0.millis, samples = 2, batch = Bench.Batch.Fixed(1)) {
      for (state <- Input.perTrial(seed)) yield state + 1
    }
}

class BrokenClass extends Suite {
  throw new IllegalStateException("no state to bench")
}

object NotASuiteObject
