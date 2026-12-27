package sbench

import scala.concurrent.duration.DurationInt
import scala.concurrent.duration.FiniteDuration

import scala.scalajs.js

private[sbench] object Platform {

  final val name = "js"

  def env(key: String): Option[String] =
    if (js.typeOf(js.Dynamic.global.process) == "undefined") None
    else {
      val value = js.Dynamic.global.process.env.selectDynamic(key)
      if (js.typeOf(value) == "string") Some(value.asInstanceOf[String]) else None
    }

  /** Whether more than one thread can run here.
    *
    * Never: web workers do not share a heap.
    */
  val supportsThreads: Boolean = false

  /** Hardware threads available, which is one here. */
  val cores: Int = 1

  /** Runs the only worker there can be, [[maxThreads]] being one. */
  def runWorkers(count: Int)(worker: Int => Unit): Unit =
    if (count == 1) worker(0)
    else throw new UnsupportedOperationException("this platform runs a single thread")

  /** V8 tiers up through Sparkplug and Maglev to TurboFan. */
  val warmup: FiniteDuration = 1.second

  /** Why this build would not measure what it ships, if it would not: code
    * linked without the optimizer runs slower, and not uniformly so.
    */
  val buildWarning: Option[String] =
    if (scala.scalajs.LinkingInfo.productionMode) None
    else Some("linked without full optimization, so results do not reflect production code: link with fullLinkJS")

  private def process: Option[js.Dynamic] =
    if (js.typeOf(js.Dynamic.global.process) == "undefined") None else Some(js.Dynamic.global.process)

  private def processField(name: String): Option[String] =
    process.map(_.selectDynamic(name)).filter(js.typeOf(_) == "string").map(_.asInstanceOf[String])

  /** What runs the code, for results to be told apart by: the Node.js version,
    * if it is Node.js, and how the code was linked.
    */
  def runtime: Seq[(String, String)] =
    processField("version").map("node" -> _).toSeq :+
      ("optimized" -> scala.scalajs.LinkingInfo.productionMode.toString)

  /** Operating system Node.js reports, if it is Node.js. */
  def os: Option[String] = processField("platform")

  /** Processor architecture Node.js reports, if it is Node.js. */
  def arch: Option[String] = processField("arch")

  /** The text of the file at `path`, or nothing if there is no such file, which
    * takes Node.js: a browser has no files to read.
    */
  def readFile(path: String): Option[String] = {
    val fs = builtin("fs")
    val resolved = builtin("path").resolve(path)
    if (!fs.existsSync(resolved).asInstanceOf[Boolean]) None
    else Some(fs.readFileSync(resolved, "utf8").asInstanceOf[String])
  }

  /** Write `text` to the file at `path`, creating the directories it needs,
    * which takes Node.js: a browser has no files to write.
    */
  def writeFile(path: String, text: String): Unit = {
    val fs = builtin("fs")
    val resolved = builtin("path").resolve(path)
    fs.mkdirSync(builtin("path").dirname(resolved), js.Dynamic.literal(recursive = true))
    fs.writeFileSync(resolved, text, "utf8")
    ()
  }

  /** A module Node.js ships, from an ES module as well as from CommonJS. */
  private def builtin(name: String): js.Dynamic = {
    val node = process.getOrElse(throw new UnsupportedOperationException("writing a file needs Node.js"))
    if (js.typeOf(node.getBuiltinModule) == "function") node.getBuiltinModule(name)
    else if (js.typeOf(js.Dynamic.global.require) == "function") js.Dynamic.global.require(name)
    else throw new UnsupportedOperationException("writing a file from an ES module needs Node.js 20.16 or later")
  }
}
