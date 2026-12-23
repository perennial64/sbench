lazy val root = project
  .in(file("."))
  .enablePlugins(SBenchPlugin)
  .settings(
    scalaVersion := sys.props("scala.version"),
    libraryDependencies += "org.scalameta" %% "munit" % "1.2.0" % Test,
    // Only a forked JVM sees this
    Bench / javaOptions += "-Dsbench.forked=true",
  )
