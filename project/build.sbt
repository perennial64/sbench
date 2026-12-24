// The sbt plugin, compiled into this build's own definition for examples to use
Compile / unmanagedSourceDirectories ++= {
  val plugin = baseDirectory.value.getParentFile / "plugins" / "sbt" / "src" / "main"
  Seq(plugin / "scala", plugin / "scala-2.12")
}
