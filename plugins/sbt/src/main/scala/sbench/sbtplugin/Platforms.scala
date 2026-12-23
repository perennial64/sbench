package sbench.sbtplugin

import scala.util.Try

import sbt._

// The Scala.js and Scala Native plugins are on a build's classpath only when it
// uses them, so nothing here names their classes.

/** Benchmarks of a Scala.js project, linked as for production. */
object SBenchScalaJSPlugin extends AutoPlugin {

  private val available = Platforms.present("org.scalajs.sbtplugin.ScalaJSPlugin$")

  override def trigger: PluginTrigger = allRequirements

  override def requires: Plugins =
    SBenchPlugin && (if (available) ScalaJSWiring.plugin else Unavailable)

  override def projectSettings: Seq[Setting[_]] =
    if (available) ScalaJSWiring.settings else Nil
}

/** Benchmarks of a Scala Native project, built for release. */
object SBenchScalaNativePlugin extends AutoPlugin {

  private val available = Platforms.present("scala.scalanative.sbtplugin.ScalaNativePlugin$")

  override def trigger: PluginTrigger = allRequirements

  override def requires: Plugins =
    SBenchPlugin && (if (available) ScalaNativeWiring.plugin else Unavailable)

  override def projectSettings: Seq[Setting[_]] =
    if (available) ScalaNativeWiring.settings else Nil
}

/** What a platform plugin requires when its platform is missing, which no
  * project ever has.
  */
object Unavailable extends AutoPlugin {
  override def trigger: PluginTrigger = noTrigger
}

private object Platforms {

  def present(name: String): Boolean =
    Try(Class.forName(name, false, getClass.getClassLoader)).isSuccess
}

private object ScalaJSWiring {

  import org.scalajs.sbtplugin.ScalaJSPlugin
  import org.scalajs.sbtplugin.ScalaJSPlugin.autoImport._
  import sbt.Keys._
  import SBenchPlugin.autoImport._

  def plugin: AutoPlugin = ScalaJSPlugin

  def settings: Seq[Setting[_]] =
    inConfig(Bench)(ScalaJSPlugin.testConfigSettings) ++ Seq(
      Bench / scalaJSStage := FullOptStage,
      Bench / fork := false,
    )
}

private object ScalaNativeWiring {

  import scala.scalanative.build.Mode
  import scala.scalanative.sbtplugin.ScalaNativePlugin
  import scala.scalanative.sbtplugin.ScalaNativePlugin.autoImport._
  import scala.scalanative.sbtplugin.ScalaNativePluginInternal
  import sbt.Keys._
  import SBenchPlugin.autoImport._

  def plugin: AutoPlugin = ScalaNativePlugin

  def settings: Seq[Setting[_]] =
    inConfig(Bench)(ScalaNativePluginInternal.scalaNativeTestSettings) ++ Seq(
      Bench / crossTarget := crossTarget.value / "bench",
      Bench / nativeConfig := {
        val config = (Bench / nativeConfig).value
        if (sys.env.contains("SCALANATIVE_MODE")) config else config.withMode(Mode.releaseFast)
      },
      Bench / fork := false,
    )
}
