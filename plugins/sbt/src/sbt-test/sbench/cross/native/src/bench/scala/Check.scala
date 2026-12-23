object Check {
  def built(): Option[String] =
    if (scala.scalanative.meta.LinktimeInfo.releaseMode) None else Some("built in debug mode")
}
