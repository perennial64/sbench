package sbench.sbtplugin

/** What the sbt plugin's published builds generate, standing in for it where
  * this build uses the plugin's sources.
  */
private[sbtplugin] object BuildInfo {
  val organization: String = "xyz.perennial"
  val version: String = "in-build"
}
