object Check {
  def built(): Option[String] =
    if (scala.scalajs.LinkingInfo.productionMode) None else Some("linked for development")
}
