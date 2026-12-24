lazy val separate = taskKey[Unit]("Fails if benchmarks and tests share a binary")

lazy val shared = Seq(
  scalaVersion := sys.props("scala.version"),
  Bench / unmanagedSourceDirectories += (LocalRootProject / baseDirectory).value / "shared",
)

lazy val alone = Seq(
  Bench / unmanagedSourceDirectories += (LocalRootProject / baseDirectory).value / "files",
  Bench / envVars += "SBENCH_LOCK" -> ((LocalRootProject / baseDirectory).value / "busy").getAbsolutePath,
)

lazy val jvm = project
  .enablePlugins(SBenchPlugin)
  .settings(shared, alone, Bench / javaOptions += "-Dsbench.forked=true")

lazy val js = project.enablePlugins(ScalaJSPlugin, SBenchPlugin).settings(shared)

lazy val nat = project
  .in(file("native"))
  .enablePlugins(ScalaNativePlugin, SBenchPlugin)
  .settings(
    shared,
    alone,
    // Wherever either line of sbt puts them, the two are binaries of their own
    separate := {
      val tests = (Test / nativeLink).value.toString
      val benches = (Bench / nativeLink).value.toString
      if (tests == benches) sys.error(s"benchmarks and tests share $tests")
    },
  )

lazy val root = project.in(file(".")).aggregate(jvm, js, nat)

