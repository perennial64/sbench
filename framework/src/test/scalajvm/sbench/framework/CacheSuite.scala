package sbench.framework

import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.nio.file.Path

import sbench.History
import sbt.testing.Event
import sbt.testing.EventHandler
import sbt.testing.Logger
import sbt.testing.SuiteSelector
import sbt.testing.TaskDef

class CacheSuite extends munit.FunSuite {

  /** Run `Tiny` with `args`, returning what was logged, line by line. */
  private def run(args: String*): Seq[String] = runSuite("sbench.framework.Tiny", args: _*)

  private def runSuite(suite: String, args: String*): Seq[String] = {
    val framework = new Framework
    val runner = framework.runner(args.toArray, Array.empty, getClass.getClassLoader)
    val task = new TaskDef(suite, framework.fingerprints().head, false, Array(new SuiteSelector))
    val logged = collection.mutable.Buffer.empty[String]
    val logger = new Logger {
      def ansiCodesSupported(): Boolean = false
      def error(msg: String): Unit = logged += msg
      def warn(msg: String): Unit = logged += msg
      def info(msg: String): Unit = logged += msg
      def debug(msg: String): Unit = ()
      def trace(t: Throwable): Unit = ()
    }

    runner
      .tasks(Array(task))
      .foreach(_.execute(new EventHandler { def handle(event: Event): Unit = () }, Array(logger)))
    runner.done()
    logged.toList.flatMap(_.split("\n"))
  }

  /** How a compact line compares with earlier runs, if it does. */
  private def verdictOf(line: String): Option[String] =
    Seq("slower", "faster", "no change", "uncertain").find(line.endsWith)

  private def history(dir: Path): History.Store =
    History.read(new String(Files.readAllBytes(dir.resolve("history.json")), StandardCharsets.UTF_8))

  test("the first run is kept, and the next is compared with it") {
    val dir = Files.createTempDirectory("sbench-cache")
    val first = run("--no-color", "--compact", "--cache", dir.toString)
    val second = run("--no-color", "--compact", "--cache", dir.toString)

    assertEquals(verdictOf(first.head), None)
    assert(verdictOf(second.head).isDefined, second.head)
    assertEquals(history(dir).track("Tiny.adds").map(_.points.length), Some(2))
  }

  test("a run compared with earlier ones says by how much, and against what") {
    val dir = Files.createTempDirectory("sbench-cache")
    run("--no-color", "--cache", dir.toString)
    // As if every earlier run had taken a quarter of an hour. Which verdict
    // that gets rests on how settled the run is, which two samples are not
    val slow = history(dir).tracks.map(track => track.copy(points = track.points.map(_.copy(ns = 9e11))))
    Files.write(dir.resolve("history.json"), History.write(History.Store(History.schema, slow)).getBytes("UTF-8"))

    val logged = run("--no-color", "--detailed", "--cache", dir.toString)
    val change = logged.find(_.trim.startsWith("change:")).getOrElse(fail(logged.mkString("\n")))

    assert(change.contains("[-100% -100% -100%]"), change)
    assert(change.endsWith("against the last run, noise 5%"), change)
  }

  test("a run kept as a baseline is compared with by name, and the baseline left as it was") {
    val dir = Files.createTempDirectory("sbench-cache")
    val saving = run("--no-color", "--cache", dir.toString, "--save-baseline", "main")
    val kept = Files.readAllBytes(dir.resolve("baselines/main.json"))

    val logged = run("--no-color", "--detailed", "--cache", dir.toString, "--baseline", "main")
    val change = logged.find(_.trim.startsWith("change:")).getOrElse(fail(logged.mkString("\n")))

    assert(saving.contains("kept as baseline main"), saving)
    assert(change.endsWith("against baseline main, noise 5%"), change)
    assert(java.util.Arrays.equals(Files.readAllBytes(dir.resolve("baselines/main.json")), kept))
  }

  test("a baseline that does not exist is said so, and the run goes on uncompared") {
    val dir = Files.createTempDirectory("sbench-cache")
    val logged = run("--no-color", "--compact", "--cache", dir.toString, "--baseline", "nope")

    assert(logged.exists(_.startsWith("no baseline named nope in ")), logged)
    assertEquals(verdictOf(logged.find(_.startsWith("Tiny.adds")).get), None)
    assertEquals(logged.last, "1 benchmark")
  }

  test("a benchmark that declared its work shows its change in throughput too") {
    val dir = Files.createTempDirectory("sbench-cache")
    runSuite("sbench.framework.Counted", "--no-color", "--cache", dir.toString)
    val logged = runSuite("sbench.framework.Counted", "--no-color", "--detailed", "--cache", dir.toString)
    val at = logged.indexWhere(_.trim.startsWith("change: time"))

    assert(at >= 0, logged.mkString("\n"))
    assert(logged(at + 1).trim.startsWith("thrpt ["), logged.mkString("\n"))
  }

  test("earlier runs that cannot be read are said so, and the run goes on and starts over") {
    val dir = Files.createTempDirectory("sbench-cache")
    Files.write(dir.resolve("history.json"), "not json".getBytes("UTF-8"))

    val logged = run("--no-color", "--compact", "--cache", dir.toString)

    assert(logged.exists(_.startsWith("cannot read earlier runs from ")), logged)
    assertEquals(logged.last, "1 benchmark")
    assertEquals(history(dir).track("Tiny.adds").map(_.points.length), Some(1))
  }
}

object Counted extends sbench.Suite {
  bench(
    "adds",
    warmup = scala.concurrent.duration.Duration.Zero,
    samples = 2,
    batch = sbench.Bench.Batch.Fixed(1),
    work = sbench.Bench.Work.Ops(1000),
  ) {
    for (seed <- sbench.Input.perTrial(1)) yield seed + 1
  }
}
