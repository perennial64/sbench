import org.scalajs.linker.interface.ModuleKind
import scala.scalanative.build.LTO

val scala212 = "2.12.20"
val scala213 = "2.13.17"
val scala3 = "3.3.7"

val allScalaVersions = Seq(scala212, scala213, scala3)

ThisBuild / organization := "io.github.perennial64"
ThisBuild / organizationName := "perennial64"
ThisBuild / version := "0.1.0-SNAPSHOT"

ThisBuild / homepage := Some(url("https://github.com/perennial64/sbench"))
ThisBuild / licenses := Seq(License.MIT)
ThisBuild / scmInfo := Some(
  ScmInfo(url("https://github.com/perennial64/sbench"), "scm:git:https://github.com/perennial64/sbench.git")
)

ThisBuild / developers := List(
  Developer(
    "perennial64",
    "perennial64",
    "348435619+perennial64@users.noreply.github.com",
    url("https://github.com/perennial64"),
  )
)

ThisBuild / publishTo := {
  if (isSnapshot.value) Some("central-snapshots".at("https://central.sonatype.com/repository/maven-snapshots/"))
  else localStaging.value
}

ThisBuild / scalaVersion := scala3
ThisBuild / versionScheme := Some("early-semver")

lazy val commonSettings = Seq(
  scalacOptions ++= Seq("-deprecation", "-feature", "-unchecked", "-encoding", "utf-8"),
  scalacOptions ++=
    (CrossVersion.partialVersion(scalaVersion.value) match {
      case Some((2, _)) => Seq("-Xlint")
      case _ => Seq("-source:3.3", "-Wunused:all", "-Ysafe-init")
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
  .enablePlugins(BuildInfoPlugin)
  .settings(commonSettings)
  // The version results files are written by
  .settings(buildInfo("sbench"))
  .settings(
    name := "sbench-runner",
    description := "sbench suites, options and reporting",
    libraryDependencies ++= Seq(
      "com.lihaoyi" %%% "fansi" % "0.5.1",
      "com.lihaoyi" %%% "mainargs" % "0.7.8",
      "com.lihaoyi" %%% "upickle" % "4.4.3",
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

/** The library version a build tool plugin adds to the builds it is used in. */
def buildInfo(pkg: String) = Seq(
  buildInfoKeys := Seq[BuildInfoKey](organization, version),
  buildInfoPackage := pkg,
  buildInfoOptions += BuildInfoOption.PackagePrivate,
)

lazy val pluginRuntime: Seq[ProjectReference] =
  Seq(core, runner, framework).flatMap { matrix =>
    Seq(matrix.jvm(scala3), matrix.js(scala3), matrix.native(scala3)).map(p => p: ProjectReference)
  }

lazy val sbtSBench = project
  .in(file("plugins/sbt"))
  .enablePlugins(SbtPlugin, BuildInfoPlugin)
  .settings(buildInfo("sbench.sbtplugin"))
  .settings(
    name := "sbt-sbench",
    description := "sbench benchmarks in sbt, apart from tests",
    crossScalaVersions := Seq(scala212, SbtLine.sbt2Scala),
    scalaVersion := scala212,
    scalacOptions ++= Seq("-deprecation", "-feature", "-unchecked") ++
      (if (scalaBinaryVersion.value == "2.12") Seq("-Xlint") else Seq("-Wunused:all")),
    pluginCrossBuild / sbtVersion := SbtLine.of(scalaBinaryVersion.value).sbt,
    // Platform plugins are wired only when a build has them, so never forced on
    // one, while sbt 1 needs sbt-platform-deps to cross a dependency at all
    libraryDependencies ++= {
      val line = SbtLine.of(scalaBinaryVersion.value)
      val platformDeps =
        if (line.platformDeps) Seq("org.portable-scala" % "sbt-platform-deps" % "1.0.2") else Nil
      (platformDeps ++ Seq(
        "org.scala-js" % "sbt-scalajs" % line.scalaJS % Provided,
        "org.scala-native" % "sbt-scala-native" % line.native % Provided,
      )).map(Defaults.sbtPluginExtra(_, (pluginCrossBuild / sbtBinaryVersion).value, scalaBinaryVersion.value))
    },
    scriptedLaunchOpts ++= {
      val line = SbtLine.of(scalaBinaryVersion.value)
      Seq(
        "-Xmx1g",
        s"-Dplugin.version=${version.value}",
        s"-Dscalajs.version=${line.scalaJS}",
        s"-Dnative.version=${line.native}",
        s"-Dscala.version=$scala3",
      )
    },
    scriptedBufferLog := false,
    scriptedDependencies := scriptedDependencies
      .dependsOn(pluginRuntime.map(_ / publishLocal): _*)
      .value,
  )

lazy val millSBench = project
  .in(file("plugins/mill"))
  .enablePlugins(BuildInfoPlugin)
  .settings(buildInfo("sbench.mill"))
  .settings(
    name := "mill-sbench",
    moduleName := "mill-sbench_mill1",
    description := "sbench benchmarks in Mill, as test modules of their own",
    scalaVersion := "3.9.0",
    scalacOptions ++= Seq("-deprecation", "-feature", "-unchecked", "-Wunused:all"),
    libraryDependencies += "com.lihaoyi" %% "mill-libs" % "1.3.0" % Provided,
    conflictWarning := ConflictWarning.disable,
  )

lazy val examples = projectMatrix
  .in(file("examples"))
  .enablePlugins(SBenchPlugin)
  .dependsOn(framework)
  .settings(commonSettings)
  .settings(
    name := "sbench-examples",
    description := "sbench examples",
    publish / skip := true,
    // The framework project above, in place of a published one
    libraryDependencies ~= (_.filterNot(_.name == "sbench-framework")),
    // scalafmt only knows Compile and Test on its own
    ScalafmtPlugin.scalafmtConfigSettings(Bench),
  )
  .jvmPlatform(scalaVersions = Seq(scala3))
  .jsPlatform(
    scalaVersions = Seq(scala3),
    settings = Seq(scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.CommonJSModule))),
  )
  .nativePlatform(
    scalaVersions = Seq(scala3),
    // Only the benchmarks' release build links with LTO. Enabling it for tests
    // fails on Scala Native 0.5.8 to 0.5.12 due to a known issue, fixed in 0.5.13
    // (https://github.com/scala-native/scala-native/pull/5117)
    settings = Seq(Bench / nativeConfig ~= (_.withLTO(LTO.thin))),
  )

lazy val root = project
  .in(file("."))
  .aggregate(
    core.projectRefs ++ runner.projectRefs ++ framework.projectRefs ++ examples.projectRefs ++
      Seq[ProjectReference](sbtSBench, millSBench): _*
  )
  .settings(
    name := "sbench-root",
    publish / skip := true,
    // Benchmarks live apart from Compile, so `compile` would otherwise skip them
    Compile / compile := (Compile / compile)
      .dependsOn(examples.projectRefs.map(_ / Bench / compile): _*)
      .value,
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
    "scalafmtAll",
    "scalafmtSbt",
  ).mkString(";", " ;", ""),
)

// Every artifact once, signed as Central requires
addCommandAlias(
  "publishAll",
  List(
    "publishSigned",
    s"++${SbtLine.sbt2Scala} sbtSBench/publishSigned",
    s"++$scala212",
  ).mkString(";", " ;", ""),
)
