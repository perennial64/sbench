package sbench.sbtplugin

/** What the sbt plugin's published builds generate, standing in for it where
  * this build uses the plugin's sources.
  */
private[sbtplugin] object BuildInfo {
  val organization: String = "io.github.perennial64"
  val version: String = "in-build"
}
