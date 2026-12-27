package sbench.sbtplugin

import sbt.Keys._
import sbt._

/** Benchmarks of a project, kept apart from its tests and run alone.
  *
  * Scala.js and Scala Native projects get their platform's part from
  * [[SBenchScalaJSPlugin]] and [[SBenchScalaNativePlugin]].
  */
object SBenchPlugin extends AutoPlugin {

  override def requires: Plugins = Compat.requires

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

  override def globalSettings: Compat.Settings = Seq(
    concurrentRestrictions += Tags.exclusive(Measuring)
  )

  override def projectSettings: Compat.Settings =
    inConfig(Bench)(Defaults.testSettings) ++ Compat.settings(grouping) ++ Seq(
      Bench / testFrameworks := Seq(framework),
      // Earlier runs are kept apart for every Scala version and platform, and
      // what a run is given after these overrides them
      Bench / testOptions += Tests.Argument(framework, "--cache", (crossTarget.value / "sbench").getAbsolutePath),
      Bench / parallelExecution := false,
      Bench / fork := true,
      Bench / testOnly / tags += Measuring -> 1,
      Bench / test / tags += Measuring -> 1,
      bench := Def.inputTaskDyn {
        val options = Def.spaceDelimited("<SBench option>").parsed
        val root = (ThisBuild / baseDirectory).value
        (Bench / testOnly).toTask((Seq("*", "--") ++ absolute(options, root).map(quoted)).mkString(" ", " ", ""))
      }.evaluated,
    )

  /** Arguments with the paths `--json` and `--cache` name made absolute against
    * the build's root, where the command was typed: a benchmark process starts
    * somewhere else on every platform.
    */
  private def absolute(args: Seq[String], root: File): Seq[String] = args match {
    case Seq(option @ ("--json" | "--cache"), path, rest @ _*) =>
      Seq(option, resolve(path, root)) ++ absolute(rest, root)
    case Seq(arg, rest @ _*) => arg +: absolute(rest, root)
    case _ => Nil
  }

  private def resolve(path: String, root: File): String =
    if (new File(path).isAbsolute) path else new File(root, path).getAbsolutePath

  /** An argument as `testOnly` reads it back, which splits on spaces unless an
    * argument is quoted, as a benchmark name often has to be.
    */
  private def quoted(arg: String): String =
    if (!arg.exists(char => char.isWhitespace || char == '"')) arg
    else "\"" + arg.replace("\\", "\\\\").replace("\"", "\\\"") + "\""

  private def grouping: Def.Initialize[Task[Seq[Tests.Group]]] = Def.task {
    val forked = (Bench / fork).value
    val options = (Bench / forkOptions).value
    val policy = if (forked) Tests.SubProcess(options) else Tests.InProcess

    Seq(new Tests.Group("<sbench>", (Bench / definedTests).value, policy, Seq(Measuring -> 1)))
  }
}
