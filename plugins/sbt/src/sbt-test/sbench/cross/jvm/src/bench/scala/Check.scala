object Check {
  // Only a forked JVM is given this
  def built(): Option[String] =
    if (sys.props.contains("sbench.forked")) None else Some("measured inside sbt's JVM")
}
