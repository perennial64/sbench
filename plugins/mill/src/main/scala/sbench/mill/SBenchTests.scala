package sbench.mill

import _root_.mill.*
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
  override def testForked(args: String*): Task.Command[(msg: String, results: Seq[TestResult])] =
    Task.Command(exclusive = true) {
      testTask(Task.Anon(testArgsDefault() ++ args), Task.Anon(Seq.empty[String]))()
    }

  override def testOnly(args: String*): Task.Command[(msg: String, results: Seq[TestResult])] = {
    val (selectors, options) = args.indexOf("--") match {
      case -1 => (args, Seq.empty)
      case at => (args.take(at), args.drop(at + 1))
    }

    Task.Command(exclusive = true) {
      testTask(Task.Anon(testArgsDefault() ++ options), Task.Anon(selectors))()
    }
  }

  override def mvnDeps: T[Seq[Dep]] = Task {
    super.mvnDeps() :+ mvn"${BuildInfo.organization}::sbench-framework::${BuildInfo.version}"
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
