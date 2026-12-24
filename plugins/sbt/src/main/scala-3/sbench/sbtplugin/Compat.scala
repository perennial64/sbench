package sbench.sbtplugin

import sbt.*
import sbt.Keys.*

/** What sbt 2 does its own way. */
private[sbtplugin] object Compat {

  import SBenchPlugin.autoImport.*

  type Settings = Seq[Setting[?]]

  /** `%%` crosses a dependency for Scala.js and Native on its own. */
  def requires: Plugins = plugins.JvmPlugin

  def settings(grouping: Def.Initialize[Task[Seq[Tests.Group]]]): Settings = Seq(
    libraryDependencies += BuildInfo.organization %% "sbench-framework" % BuildInfo.version % Bench,
    Bench / testOnly / testGrouping := Def.uncached(grouping.value),
    Bench / testSelected / testGrouping := Def.uncached(grouping.value),
    Bench / test / testGrouping := Def.uncached(grouping.value),
    Bench / testQuick / testGrouping := Def.uncached(grouping.value),
    Bench / testSelected / tags += SBenchPlugin.Measuring -> 1,
    Bench / testQuick / tags += SBenchPlugin.Measuring -> 1,
    Bench / test / cacheStores := Nil,
    Bench / testPersistentWorker := false,
  )
}

