object Helpers {
  def ran(name: String): Unit = {
    val marker = new java.io.File("target", "ran-" + name)
    marker.getParentFile.mkdirs()
    marker.createNewFile()
    ()
  }
}

class HelpersSuite extends munit.FunSuite {
  test("tests still run on their own")(assertEquals(1 + 1, 2))
}
