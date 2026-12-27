package sbench

class ResultsSuite extends munit.FunSuite {

  /** A run of the suites the runner tests use, as `--json` would write it. */
  private def recorded(): Results.Run = {
    val runner = new Runner(Seq(Quick, Broken), Options(color = Some(false)), _ => ())
    Seq(Quick, Broken).foreach(runner.measure)
    runner.unloadable("sbench.Missing", new IllegalArgumentException("not an sbench suite"))
    Results.run(1798338000000L, Seq("Quick*"), runner.part)
  }

  test("a run reads back as it was written") {
    val run = recorded()

    assertEquals(Results.read(Results.write(run)), run)
  }

  test("a run records what each benchmark measured, failed at, and was set up with") {
    val run = recorded()
    val one = run.benchmarks.find(_.name == "Quick.one").get
    val broken = run.benchmarks.find(_.name == "Broken.throwing").get

    assertEquals(run.sbench, Results.schema)
    assertEquals(run.environment.platform, Platform.name)
    assertEquals(run.filter, Seq("Quick*"))
    assertEquals(run.summary, Results.Summary(total = 3, failed = 1, unloaded = 1))

    assertEquals(one.suite, "sbench.Quick")
    assertEquals(one.status, "ok")
    assertEquals(one.settings.batch, Results.Batch("fixed", None, Some(1)))
    assertEquals(one.settings.work, Results.Work("invocation", 1))
    assertEquals(one.samples.map(_._1), Seq(1L, 1L))
    // Samples of one size are averaged rather than fitted
    assertEquals(one.estimate.map(_.method), Some("mean"))
    assertEquals(one.fit, None)

    assertEquals(broken.status, "error")
    assertEquals(broken.error, Some(Results.Error("java.lang.RuntimeException", Some("boom"))))
    assertEquals(broken.estimate, None)

    assertEquals(run.unloaded.map(_.suite), Seq("sbench.Missing"))
  }

  test("every field is written, empty and default ones included") {
    val text = Results.write(recorded())

    assert(text.contains("\"fit\": null"), text)
    assert(text.contains("\"unsettled\": []"), text)
    assert(text.contains("\"status\": \"ok\""), text)
  }

  test("a file of the first schema reads, ignoring fields it does not know") {
    val run = Results.read(ResultsSuite.schemaOne)
    val bench = run.benchmarks.head

    assertEquals(run.version, "0.1.0")
    assertEquals(run.environment.runtime("gc"), "immix")
    assertEquals(bench.estimate.map(_.ns), Some(10.76))
    assertEquals(bench.throughput.map(_.unit), Some("ops/s"))
    assertEquals(bench.samples, Seq((73043L, 786210L), (146086L, 1571203L)))
    assertEquals(bench.unsettled, Seq("outliers"))
  }

  test("a part sent between runners comes back whole, and garbage as nothing") {
    val part = new Runner(Seq(Quick), Options(), _ => ()) match {
      case runner => runner.measure(Quick); runner.part
    }

    assertEquals(Results.decode(Results.encode(part)), part)
    assertEquals(Results.decode("3 1 0"), Results.Part.none)
  }
}

object ResultsSuite {

  /** Written by hand to the first schema: change it only along with the schema
    * number.
    */
  val schemaOne: String =
    """{
      |  "sbench": 1,
      |  "version": "0.1.0",
      |  "startedAtMs": 1798338000000,
      |  "environment": {
      |    "platform": "native", "os": "Linux", "arch": "amd64", "cores": 16,
      |    "runtime": { "gc": "immix", "release": "true", "multithreading": "true" },
      |    "warnings": []
      |  },
      |  "filter": ["Basics.*"],
      |  "benchmarks": [
      |    {
      |      "name": "Basics.xorshift mix",
      |      "suite": "sbench.examples.Basics",
      |      "status": "ok",
      |      "error": null,
      |      "settings": {
      |        "warmupNs": 250000000, "samples": 30, "threads": 1,
      |        "batch": { "kind": "ramped", "sampleTimeNs": 10000000, "size": null },
      |        "work": { "kind": "ops", "count": 1 }
      |      },
      |      "estimate": { "ns": 10.76, "lowNs": 10.62, "highNs": 10.9, "confidence": 0.95, "method": "slope" },
      |      "fit": { "overheadNs": 41.2, "rSquared": 0.9991 },
      |      "stats": { "meanNs": 10.81, "medianNs": 10.74, "minNs": 10.51, "maxNs": 11.42, "stdDevNs": 0.21, "relStdDevPct": 1.9 },
      |      "outliers": { "lowSevere": 0, "lowMild": 0, "highMild": 4, "highSevere": 0 },
      |      "throughput": { "perSecond": 92936802.97, "lowPerSecond": 91743119.27, "highPerSecond": 94161958.57, "unit": "ops/s" },
      |      "unsettled": ["outliers"],
      |      "samples": [[73043, 786210], [146086, 1571203]],
      |      "addedLater": "a reader of this schema ignores it"
      |    }
      |  ],
      |  "unloaded": [],
      |  "summary": { "total": 1, "failed": 0, "unloaded": 0 }
      |}""".stripMargin
}
