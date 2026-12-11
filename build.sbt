import org.scalajs.linker.interface.ModuleKind
import scala.scalanative.build.LTO
import scala.scalanative.build.Mode

val scala212 = "2.12.20"
val scala213 = "2.13.17"
val scala3 = "3.3.7"

val allScalaVersions = Seq(scala212, scala213, scala3)

ThisBuild / organization := "xyz.perennial"
ThisBuild / organizationName := "perennial"
ThisBuild / version := "0.1.0-SNAPSHOT"
ThisBuild / scalaVersion := scala3
ThisBuild / versionScheme := Some("early-semver")

lazy val commonSettings = Seq(
  scalacOptions ++= Seq("-deprecation", "-feature", "-unchecked", "-encoding", "utf-8"),
  scalacOptions ++=
    (CrossVersion.partialVersion(scalaVersion.value) match {
      case Some((2, _)) => Seq("-Xlint")
      case _ => Seq("-source:3.3", "-Wunused:all")
    }),
  libraryDependencies += "org.scalameta" %%% "munit" % "1.2.0" % Test,
  testFrameworks += new TestFramework("munit.Framework"),
)

lazy val core = projectMatrix
  .in(file("core"))
  .settings(commonSettings)
  .settings(
    name := "sbench",
    description := "sbench",
  )
  .jvmPlatform(scalaVersions = allScalaVersions)
  .jsPlatform(
    scalaVersions = allScalaVersions,
    settings = Seq(scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.CommonJSModule))),
  )
  .nativePlatform(scalaVersions = allScalaVersions)

lazy val runner = projectMatrix
  .in(file("runner"))
  .dependsOn(core)
  .settings(commonSettings)
  .settings(
    name := "sbench-runner",
    description := "sbench suites, options and reporting",
    libraryDependencies ++= Seq(
      "com.lihaoyi" %%% "fansi" % "0.5.1",
      "com.lihaoyi" %%% "mainargs" % "0.7.8",
      ("org.portable-scala" %%% "portable-scala-reflect" % "1.1.3")
        .cross(CrossVersion.for3Use2_13),
    ),
  )
  .jvmPlatform(scalaVersions = allScalaVersions)
  .jsPlatform(
    scalaVersions = allScalaVersions,
    settings = Seq(scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.CommonJSModule))),
  )
  .nativePlatform(scalaVersions = allScalaVersions)

lazy val framework = projectMatrix
  .in(file("framework"))
  .dependsOn(runner)
  .settings(commonSettings)
  .settings(
    name := "sbench-framework",
    description := "sbench as a test framework a host can discover and run",
  )
  .jvmPlatform(
    scalaVersions = allScalaVersions,
    settings = Seq(libraryDependencies += "org.scala-sbt" % "test-interface" % "1.0"),
  )
  .jsPlatform(
    scalaVersions = allScalaVersions,
    settings = Seq(
      scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.CommonJSModule)),
      libraryDependencies +=
        ("org.scala-js" %% "scalajs-test-interface" % scalaJSVersion)
          .cross(CrossVersion.for3Use2_13),
    ),
  )
  .nativePlatform(
    scalaVersions = allScalaVersions,
    settings = Seq(libraryDependencies += "org.scala-native" %%% "test-interface" % nativeVersion),
  )

// Alias to be used instead of testOnly
lazy val bench = inputKey[Unit]("Run benchmarks")

lazy val examples = projectMatrix
  .in(file("examples"))
  .dependsOn(framework)
  .settings(commonSettings)
  .settings(
    name := "sbench-examples",
    description := "sbench examples",
    publish / skip := true,
    testFrameworks := Seq(new TestFramework("sbench.framework.Framework")),
    bench := (Test / testOnly).evaluated,
    // One benchmark at a time, since each one measures the machine it has
    Test / parallelExecution := false,
  )
  .jvmPlatform(scalaVersions = Seq(scala3))
  .jsPlatform(
    scalaVersions = Seq(scala3),
    settings = Seq(scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.CommonJSModule))),
  )
  .nativePlatform(
    scalaVersions = Seq(scala3),
    settings = Seq(nativeConfig ~= (_.withMode(Mode.releaseFast).withLTO(LTO.thin))),
  )

lazy val root = project
  .in(file("."))
  .aggregate(core.projectRefs ++ runner.projectRefs ++ framework.projectRefs: _*)
  .settings(
    name := "sbench-root",
    publish / skip := true,
  )

addCommandAlias("fmt", List("scalafmtAll", "scalafmtSbt").mkString(";", " ;", ""))

addCommandAlias(
  "fmtCheck",
  List("scalafmtCheckAll", "scalafmtSbtCheck").mkString(";", " ;", ""),
)

// Use this command before submitting a PR
addCommandAlias(
  "lint",
  List(
    "clean",
    "Test/compile",
    "examples3/Test/compile",
    "examplesJS3/Test/compile",
    "examplesNative3/Test/compile",
    "scalafmtAll",
    "scalafmtSbt",
  ).mkString(";", " ;", ""),
)
