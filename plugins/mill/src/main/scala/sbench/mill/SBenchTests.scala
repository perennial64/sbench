package sbench.mill

import _root_.mill.*
import _root_.mill.api.BuildCtx
import _root_.mill.api.JsonFormatters.given
import _root_.mill.javalib.Dep
import _root_.mill.javalib.DepSyntax
import _root_.mill.javalib.JavaModule
import _root_.mill.javalib.TestModule
import _root_.mill.javalib.testrunner.TestResult
import _root_.mill.scalajslib.TestScalaJSModule
import _root_.mill.scalanativelib.TestScalaNativeModule
import _root_.mill.scalanativelib.api.ReleaseMode

/** Benchmarks of a module, as a test module of their own run alone. */
trait SBenchTests extends TestModule with JavaModule {

  override def testFramework: T[String] = Task("sbench.framework.Framework")

  // Every suite goes to one runner in one process: a run split across processes
  // would measure benchmarks side by side and sum each part up on its own.
  override def testBatchFrameworkTasks: T[Boolean] = Task(true)

  // Exclusive commands run once everything else is done and with nothing else
  // alongside, so benchmarks of several modules take turns and never measure
  // a compilation, or each other.
  override def testForked(args: String*): Task.Command[(msg: String, results: Seq[TestResult])] = {
    val resolved = SBenchTests.absolute(args, BuildCtx.workspaceRoot)

    Task.Command(exclusive = true) {
      testTask(Task.Anon(testArgsDefault() ++ resolved), Task.Anon(Seq.empty[String]))()
    }
  }

  override def testOnly(args: String*): Task.Command[(msg: String, results: Seq[TestResult])] = {
    val (selectors, options) = args.indexOf("--") match {
      case -1 => (args, Seq.empty)
      case at => (args.take(at), SBenchTests.absolute(args.drop(at + 1), BuildCtx.workspaceRoot))
    }

    Task.Command(exclusive = true) {
      testTask(Task.Anon(testArgsDefault() ++ options), Task.Anon(selectors))()
    }
  }

  // Earlier runs are kept out of a task's own directory, which every run
  // empties, and what a run is given after this overrides it
  override def testArgsDefault: T[Seq[String]] = Task {
    val cache = BuildCtx.workspaceRoot / "out" / "sbench" / moduleSegments.parts
    super.testArgsDefault() ++ Seq("--cache", cache.toString)
  }

  override def mvnDeps: T[Seq[Dep]] = Task {
    super.mvnDeps() :+ mvn"${BuildInfo.organization}::sbench-framework::${BuildInfo.version}"
  }
}

object SBenchTests {

  /** Arguments with the paths `--json` and `--cache` name made absolute against
    * the workspace, where the command was typed: tests run in a sandbox of
    * their own.
    */
  private[mill] def absolute(args: Seq[String], root: os.Path): Seq[String] = args match {
    case Seq(option @ ("--json" | "--cache"), path, rest*) =>
      Seq(option, os.Path(path, root).toString) ++ absolute(rest, root)
    case Seq(arg, rest*) => arg +: absolute(rest, root)
    case _ => Nil
  }
}

/** Benchmarks of a Scala.js module, which Mill only links for development. */
trait SBenchJSTests extends SBenchTests with TestScalaJSModule

/** Benchmarks of a Scala Native module, built for release unless
  * `SCALANATIVE_MODE` asks otherwise.
  */
trait SBenchNativeTests extends SBenchTests with TestScalaNativeModule {

  override def releaseMode: T[ReleaseMode] = Task {
    releaseModeInput().getOrElse(ReleaseMode.ReleaseFast)
  }
}
