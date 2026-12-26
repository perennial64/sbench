package sbench.framework

/** What a host would hand a framework to load suites with. */
object TestLoader {
  def apply(): ClassLoader = getClass.getClassLoader
}
