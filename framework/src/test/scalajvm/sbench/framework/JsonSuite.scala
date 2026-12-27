package sbench.framework

import java.nio.charset.StandardCharsets
import java.nio.file.Files

import sbench.Results
import sbt.testing.Event
import sbt.testing.EventHandler
import sbt.testing.Logger
import sbt.testing.SuiteSelector
import sbt.testing.TaskDef

class JsonSuite extends munit.FunSuite {

  /** Run `Tiny` with `args`, returning what was logged, line by line. */
  private def run(args: String*): Seq[String] = {
    val framework = new Framework
    val runner = framework.runner(args.toArray, Array.empty, getClass.getClassLoader)
    val task = new TaskDef("sbench.framework.Tiny", framework.fingerprints().head, false, Array(new SuiteSelector))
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

  test("--json writes the run to the file it names, creating its directory, once it is over") {
    val dir = Files.createTempDirectory("sbench-json")
    val file = dir.resolve("nested/results.json")
    val logged = run("--no-color", "--json", file.toString)

    val saved = Results.read(new String(Files.readAllBytes(file), StandardCharsets.UTF_8))
    assertEquals(saved.benchmarks.map(_.name), Seq("Tiny.adds"))
    assertEquals(saved.summary, Results.Summary(1, 0, 0))
    assertEquals(logged.takeRight(2), List(s"results written to $file", "1 benchmark"))
  }

  test("a file that cannot be written is said so, before the summary") {
    val logged = run("--no-color", "--json", "/dev/null/results.json")

    assert(logged.init.last.startsWith("cannot write results to /dev/null/results.json: "), logged)
    assertEquals(logged.last, "1 benchmark")
  }
}
