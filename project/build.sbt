// The sbt plugin, compiled into this build's own definition for examples to use
Compile / unmanagedSourceDirectories +=
  baseDirectory.value.getParentFile / "plugins" / "sbt" / "src" / "main" / "scala"
