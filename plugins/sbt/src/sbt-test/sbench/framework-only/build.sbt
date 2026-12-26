// No plugin at all: the framework set up by hand, as any other build tool would
lazy val root = project
  .in(file("."))
  .settings(
    scalaVersion := sys.props("scala.version"),
    libraryDependencies += "io.github.perennial64" %% "sbench-framework" % sys.props("plugin.version") % Test,
    testFrameworks += new TestFramework("sbench.framework.Framework"),
    Test / fork := true,
    Test / parallelExecution := false,
    // Only a forked JVM sees these, and sbt 1 and 2 put `target` apart
    Test / javaOptions ++= Seq(
      "-Dsbench.forked=true",
      s"-Dsbench.markers=${(baseDirectory.value / "markers").getAbsolutePath}",
    ),
  )
