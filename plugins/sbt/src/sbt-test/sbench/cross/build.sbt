ThisBuild / scalaVersion := sys.props("scala.version")

lazy val shared = Seq(
  Bench / unmanagedSourceDirectories += (ThisBuild / baseDirectory).value / "shared"
)

lazy val alone = Seq(
  Bench / unmanagedSourceDirectories += (ThisBuild / baseDirectory).value / "files",
  Bench / envVars += "SBENCH_LOCK" -> ((ThisBuild / baseDirectory).value / "busy").getAbsolutePath,
)

lazy val jvm = project
  .enablePlugins(SBenchPlugin)
  .settings(shared, alone, Bench / javaOptions += "-Dsbench.forked=true")

lazy val js = project.enablePlugins(ScalaJSPlugin, SBenchPlugin).settings(shared)

lazy val nat = project
  .in(file("native"))
  .enablePlugins(ScalaNativePlugin, SBenchPlugin)
  .settings(shared, alone)

lazy val root = project.in(file(".")).aggregate(jvm, js, nat)

