package sbench.framework

/** What a host would hand a framework to load suites with, which is nothing
  * here: suites are found by name, without a class loader.
  */
object TestLoader {
  def apply(): ClassLoader = null
}
