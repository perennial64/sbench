package sbench

import History.Verdict

class HistorySuite extends munit.FunSuite {

  private val environment = Results.Environment("jvm", Some("Linux"), Some("amd64"), 8, Map("vm" -> "HotSpot"), Nil)

  private val settings =
    Results.Settings(1000000000L, 30, 1, Results.Batch("timed", Some(10000000L), None), Results.Work("invocation", 1))

  /** A successful result of `ns`, with an interval of `halfPct` either way. */
  private def result(ns: Double, halfPct: Double = 1.0, name: String = "S.b"): Results.Benchmark = {
    val half = ns * halfPct / 100.0
    Results.Benchmark(
      name,
      "sbench.S",
      "ok",
      None,
      settings,
      Some(Results.Estimate(ns, ns - half, ns + half, 0.95, "mean")),
      None,
      None,
      None,
      None,
      Nil,
      Nil,
    )
  }

  private def store(runs: Double*): History.Store = storeWithin(1.0)(runs: _*)

  /** Earlier runs, each with an interval of `halfPct` either way. */
  private def storeWithin(halfPct: Double)(runs: Double*): History.Store = {
    val half = halfPct / 100.0
    History.Store(
      History.schema,
      Seq(
        History.Track(
          "S.b",
          environment,
          settings,
          runs.map(ns => History.Point(ns, ns * (1.0 - half), ns * (1.0 + half), 0L)),
        )
      ),
    )
  }

  private def compare(store: History.Store, now: Results.Benchmark, in: Results.Environment = environment) =
    History.compare(store, in, now, History.defaultNoisePct)

  private def verdict(store: History.Store, now: Results.Benchmark): Verdict =
    compare(store, now) match {
      case Some(compared: History.Compared) => compared.verdict
      case other => fail(s"expected a comparison, got $other")
    }

  test("a benchmark without history is not compared") {
    assertEquals(compare(History.Store.empty, result(10)), None)
  }

  test("a change is called only when its whole interval clears the noise margin") {
    assertEquals(verdict(store(10), result(12)), Verdict.Slower)
    assertEquals(verdict(store(10), result(8)), Verdict.Faster)
    assertEquals(verdict(store(10), result(10.3)), Verdict.Same)
    // Beyond the margin, but with an interval reaching back into it
    assertEquals(verdict(store(10), result(10.6, halfPct = 3.0)), Verdict.Uncertain)
  }

  test("an uncertain earlier run makes a change uncertain too") {
    assertEquals(verdict(store(10), result(9.2)), Verdict.Faster)
    assertEquals(verdict(storeWithin(5.0)(10), result(9.2)), Verdict.Uncertain)
  }

  test("a result too scattered to be taken at face value calls no change") {
    assertEquals(verdict(store(10), result(12).copy(unsettled = Seq("outliers"))), Verdict.Uncertain)
    assertEquals(verdict(store(10), result(10.2).copy(unsettled = Seq("outliers"))), Verdict.Same)
  }

  test("one odd run among the earlier ones neither moves the baseline nor widens the margin") {
    val runs = store(10, 10.1, 9.9, 10, 20)

    assertEquals(verdict(runs, result(10.3)), Verdict.Same)
    assertEquals(verdict(runs, result(12)), Verdict.Slower)
    compare(runs, result(12)) match {
      case Some(compared: History.Compared) =>
        assertEqualsDouble(compared.ratio, 1.2, 1e-9)
        assertEquals(compared.against, History.Runs(5))
        assertEquals(compared.noisePct, History.defaultNoisePct)
      case other => fail(s"expected a comparison, got $other")
    }
  }

  test("a benchmark that wanders from run to run widens its own noise margin") {
    val runs = store(10, 12, 8, 11, 9)

    assertEquals(verdict(runs, result(13)), Verdict.Same)
    compare(runs, result(13)) match {
      case Some(compared: History.Compared) => assert(compared.noisePct > 40.0, compared)
      case other => fail(s"expected a comparison, got $other")
    }
  }

  test("a history from another runtime, machine, build or setup starts over instead") {
    def restarted(now: Results.Benchmark, in: Results.Environment) = compare(store(10), now, in)

    assertEquals(
      restarted(result(10), environment.copy(runtime = Map("vm" -> "OpenJ9"))),
      Some(History.Restarted("runtime changed: vm")),
    )
    assertEquals(restarted(result(10), environment.copy(cores = 4)), Some(History.Restarted("core count changed")))
    assertEquals(
      restarted(result(10), environment.copy(warnings = List("debug"))),
      Some(History.Restarted("build mode changed")),
    )
    assertEquals(
      restarted(result(10).copy(settings = settings.copy(threads = 2)), environment),
      Some(History.Restarted("settings changed")),
    )
    // The host's names for its system and processor change nothing
    assertEquals(verdict(store(10), result(10)), Verdict.Same)
    assert(
      compare(store(10), result(10), environment.copy(os = Some("linux"))).exists(_.isInstanceOf[History.Compared])
    )
  }

  test("a run adds its successful results, keeping the last few and what it left out") {
    val earlier = History.Store(
      History.schema,
      store(1, 2, 3, 4, 5).tracks ++ Seq(
        History.Track("S.untouched", environment, settings, Seq(History.Point(7, 7, 7, 0L)))
      ),
    )
    val updated = History.update(earlier, environment, Seq(result(6)), atMs = 42L)

    assertEquals(updated.track("S.b").get.points.map(_.ns), Seq(2.0, 3.0, 4.0, 5.0, 6.0))
    assertEquals(updated.track("S.b").get.points.last.atMs, 42L)
    assertEquals(updated.track("S.untouched"), earlier.track("S.untouched"))

    val failed = result(6).copy(status = "error", estimate = None)
    assertEquals(History.update(earlier, environment, Seq(failed), 42L), earlier)

    val moved = History.update(earlier, environment.copy(cores = 4), Seq(result(6)), 42L)
    assertEquals(moved.track("S.b").get.points.map(_.ns), Seq(6.0))
  }

  test("a change shows as a signed percentage, and one past ten times as slow only as such") {
    def shown(ratio: Double) =
      Reporter.changeBrief(History.Compared(ratio, ratio, ratio, History.Runs(1), 5.0, Verdict.Uncertain)).plainText

    assertEquals(shown(1.082), "+8.2% uncertain")
    assertEquals(shown(0.5), "-50% uncertain")
    assertEquals(shown(1e9), ">+1000% uncertain")
    assertEquals(shown(Double.PositiveInfinity), ">+1000% uncertain")
  }

  test("a named baseline is compared with as a single run, and says so") {
    val baseline = History.update(History.Store.empty, environment, Seq(result(10)), 1L, keep = 1)

    History.compareWith("main", baseline, environment, result(12), History.defaultNoisePct) match {
      case Some(compared: History.Compared) =>
        assertEquals(compared.against, History.Named("main"))
        assertEquals(compared.verdict, Verdict.Slower)
      case other => fail(s"expected a comparison, got $other")
    }
    assertEquals(History.compareWith("main", baseline, environment, result(10, name = "S.other"), 5.0), None)
    assertEquals(
      History.compareWith("main", baseline, environment.copy(cores = 4), result(10), 5.0),
      Some(History.Incomparable("main", "core count changed")),
    )
  }

  test("saving a baseline keeps the last result of each benchmark, and the rest it had") {
    val earlier = History.update(History.Store.empty, environment, Seq(result(1), result(7, name = "S.other")), 1L, 1)
    val saved = History.update(earlier, environment, Seq(result(2)), 2L, keep = 1)

    assertEquals(saved.track("S.b").get.points.map(_.ns), Seq(2.0))
    assertEquals(saved.track("S.other").get.points.map(_.ns), Seq(7.0))
  }

  test("a change spells out time, throughput with its ends swapped, or why it was not compared") {
    val compared = History.Compared(1.25, 1.2, 1.3, History.Named("main"), 5.0, Verdict.Slower)
    def rows(change: History.Change, throughput: Boolean) =
      Reporter.changeRows(change, throughput).map(_.plainText).toList

    assertEquals(
      rows(compared, throughput = false),
      List("change: [+20% +25% +30%]  slower against baseline main, noise 5%"),
    )
    assertEquals(
      rows(compared, throughput = true),
      List(
        "change: time  [+20% +25% +30%]  slower against baseline main, noise 5%",
        "        thrpt [-23.08% -20% -16.67%]",
      ),
    )
    assertEquals(
      rows(History.Incomparable("main", "settings changed"), throughput = false),
      List("change: not compared with baseline main, settings changed"),
    )
    assertEquals(
      rows(History.Restarted("core count changed"), throughput = true),
      List("change: history restarted, core count changed"),
    )
  }

  test("a history reads back as it was written") {
    val written = History.update(store(1, 2), environment, Seq(result(3)), 42L)

    assertEquals(History.read(History.write(written)), written)
  }
}
