package sbench.sbtplugin

import org.portablescala.sbtplatformdeps.PlatformDepsPlugin
import org.portablescala.sbtplatformdeps.PlatformDepsPlugin.autoImport._
import sbt.Keys._
import sbt._

/** Benchmarks of a project, kept apart from its tests and run alone.
  *
  * Scala.js and Scala Native projects get their platform's part from
  * [[SBenchScalaJSPlugin]] and [[SBenchScalaNativePlugin]].
  */
object SBenchPlugin extends AutoPlugin {

  override def requires: Plugins = plugins.JvmPlugin && PlatformDepsPlugin

  override def trigger: PluginTrigger = noTrigger

  object autoImport {

    /** Where benchmarks are compiled and run, on top of what tests have. */
    val Bench: Configuration = config("bench").extend(Test).describedAs("SBench benchmarks")

    val bench: InputKey[Unit] = inputKey[Unit]("Run benchmarks, passing every argument to SBench")
  }

  import autoImport._

  /** What every task measuring a benchmark carries, for nothing else to run
    * alongside it.
    */
  val Measuring: Tags.Tag = Tags.Tag("sbench")

  private val framework = new TestFramework("sbench.framework.Framework")

  override def projectConfigurations: Seq[Configuration] = Seq(Bench)

  override def globalSettings: Seq[Setting[_]] = Seq(
    concurrentRestrictions += Tags.exclusive(Measuring)
  )

  override def projectSettings: Seq[Setting[_]] =
    inConfig(Bench)(Defaults.testSettings) ++ Seq(
      libraryDependencies += BuildInfo.organization %%% "sbench-framework" % BuildInfo.version % Bench,
      Bench / testFrameworks := Seq(framework),
      Bench / parallelExecution := false,
      Bench / fork := true,
      Bench / testOnly / tags += Measuring -> 1,
      Bench / testOnly / testGrouping := grouping.value,
      Bench / test / tags += Measuring -> 1,
      Bench / test / testGrouping := grouping.value,
      bench := Def.inputTaskDyn {
        val options = Def.spaceDelimited("<SBench option>").parsed
        (Bench / testOnly).toTask((Seq("*", "--") ++ options).mkString(" ", " ", ""))
      }.evaluated,
    )

  private def grouping: Def.Initialize[Task[Seq[Tests.Group]]] = Def.task {
    val forked = (Bench / fork).value
    val options = (Bench / forkOptions).value
    val policy = if (forked) Tests.SubProcess(options) else Tests.InProcess

    Seq(new Tests.Group("<sbench>", (Bench / definedTests).value, policy, Seq(Measuring -> 1)))
  }
}
