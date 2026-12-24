import org.scalajs.sbtplugin.ScalaJSPlugin.autoImport.scalaJSVersion
import scala.scalanative.sbtplugin.ScalaNativePlugin.autoImport.nativeVersion

/** The oldest sbt of a line the sbt plugin works with, and the oldest platform
  * plugins it is wired against there.
  */
final case class SbtLine(sbt: String, scalaJS: String, native: String, platformDeps: Boolean)

object SbtLine {

  val sbt2Scala = "3.9.0"

  def of(scalaBinary: String): SbtLine = scalaBinary match {
    case "2.12" => SbtLine("1.9.0", scalaJSVersion, nativeVersion, platformDeps = true)
    // The first releases of either platform plugin for sbt 2
    case _ => SbtLine("2.1.0", "1.22.0", "0.5.11", platformDeps = false)
  }
}
