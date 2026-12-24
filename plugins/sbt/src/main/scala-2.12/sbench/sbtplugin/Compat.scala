package sbench.sbtplugin

import org.portablescala.sbtplatformdeps.PlatformDepsPlugin
import org.portablescala.sbtplatformdeps.PlatformDepsPlugin.autoImport._
import sbt.Keys._
import sbt._

/** What sbt 1 does its own way. */
private[sbtplugin] object Compat {

  import SBenchPlugin.autoImport._

  type Settings = Seq[Setting[_]]

  /** sbt-platform-deps is what crosses a dependency for Scala.js and Native. */
  def requires: Plugins = plugins.JvmPlugin && PlatformDepsPlugin

  def settings(grouping: Def.Initialize[Task[Seq[Tests.Group]]]): Settings = Seq(
    libraryDependencies += BuildInfo.organization %%% "sbench-framework" % BuildInfo.version % Bench,
    Bench / testOnly / testGrouping := grouping.value,
    Bench / test / testGrouping := grouping.value,
  )
}
