package sbench.framework

import scala.collection.mutable.ListBuffer
import scala.concurrent.duration.DurationInt

import sbench.Bench
import sbench.Input
import sbench.Suite

object Quick extends Suite {
  bench("one", warmup = 0.millis, samples = 2, batch = Bench.Batch.Fixed(1)) {
    for (seed <- Input.perTrial(1)) yield seed + 1
  }

  bench("two", warmup = 0.millis, samples = 2, batch = Bench.Batch.Fixed(1)) {
    for (seed <- Input.perTrial(2)) yield seed + 1
  }
}

object Broken extends Suite {
  private def boom(): Int = throw new RuntimeException("boom")

  bench("throwing", warmup = 0.millis, samples = 2, batch = Bench.Batch.Fixed(1)) {
    for (_ <- Input.perTrial(0)) yield boom()
  }
}

class RunnerSuite extends munit.FunSuite {

  private val escape = 27.toChar.toString

  /** Drive a run the way a host does: suite by suite, summed up at the end. */
  private def run(options: Options): (List[String], Seq[String]) = {
    val written = ListBuffer.empty[String]
    val suites = Seq(Quick, Broken)
    val runner = new Runner(suites, options, written += _)
    val measured = suites.flatMap(runner.measure)

    written += runner.summary()

    (written.toList, measured.map(_._1))
  }

  test("every benchmark is named by its suite and reported in order") {
    val (written, measured) = run(Options(color = Some(false)))

    assertEquals(measured, Seq("Quick.one", "Quick.two", "Broken.throwing"))
    assert(written.head.startsWith("Quick.one"), written.head)
    assertEquals(written.last, "3 benchmarks, 1 failed")
  }

  test("a filter is matched against the qualified name") {
    val (_, measured) = run(Options(filter = Seq("Quick*"), color = Some(false)))

    assertEquals(measured, Seq("Quick.one", "Quick.two"))
  }

  test("a name read off the report selects itself") {
    val (_, measured) = run(Options(filter = Seq("Quick.two"), color = Some(false)))

    assertEquals(measured, Seq("Quick.two"))
  }

  test("a filter matching nothing runs nothing and says so") {
    val (written, measured) = run(Options(filter = Seq("absent*"), color = Some(false)))

    assertEquals(measured, Nil)
    assertEquals(written, List("0 benchmarks"))
  }

  test("a throwing benchmark is reported in place, not thrown") {
    val (written, measured) = run(Options(filter = Seq("Broken*"), color = Some(false)))

    assertEquals(measured, Seq("Broken.throwing"))
    assert(written.head.contains("failed: boom"), written.head)
  }

  test("colors are left out when asked") {
    val (plain, _) = run(Options(color = Some(false)))
    val (colored, _) = run(Options(color = Some(true)))

    assert(!plain.exists(_.contains(escape)), plain.toString)
    assert(colored.exists(_.contains(escape)), colored.toString)
  }

  test("detail is spelled out or kept to a line") {
    val (long, _) = run(Options(detailed = Some(true), color = Some(false)))
    val (short, _) = run(Options(detailed = Some(false), color = Some(false)))

    assert(long.head.count(_ == '\n') > short.head.count(_ == '\n'), long.head)
  }
}
