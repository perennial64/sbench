lazy val root = project
  .in(file("."))
  .enablePlugins(SBenchPlugin)
  .settings(
    scalaVersion := sys.props("scala.version"),
    libraryDependencies += "org.scalameta" %% "munit" % "1.2.0" % Test,
    // Only a forked JVM sees these, and sbt 1 and 2 put `target` apart
    Bench / javaOptions ++= Seq(
      "-Dsbench.forked=true",
      s"-Dsbench.markers=${(baseDirectory.value / "markers").getAbsolutePath}",
    ),
  )
