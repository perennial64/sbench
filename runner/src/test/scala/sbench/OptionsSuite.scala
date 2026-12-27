package sbench

class OptionsSuite extends munit.FunSuite {

  private def selected(filter: String*): Seq[String] =
    OptionsSuite.names.filter(Options(filter).selects)

  test("no filter takes everything") {
    assertEquals(selected(), OptionsSuite.names)
  }

  test("a name matches itself and nothing longer") {
    assertEquals(selected("Basics.sum of 1M ints"), Seq("Basics.sum of 1M ints"))
  }

  test("a label takes the suite it names") {
    assertEquals(selected("Basics*"), OptionsSuite.names.filter(_.startsWith("Basics.")))
    assertEquals(selected("Basics"), Nil)
  }

  test("stars stand anywhere") {
    assertEquals(selected("*per element"), Seq("Basics.sum of 1M ints, per element"))
    assertEquals(selected("*counter*"), Seq("Threads.counter per thread", "Threads.shared counter"))
  }

  test("a question mark stands for one character") {
    assertEquals(selected("Checks.wrong e?pectation"), Seq("Checks.wrong expectation"))
    assertEquals(selected("Checks.wrong e?ectation"), Nil)
  }

  test("metacharacters are matched as themselves") {
    assertEquals(selected("Basics.sum (1M)"), Seq("Basics.sum (1M)"))
    assertEquals(selected("Basics.sum .1M."), Nil)
  }

  test("several patterns add up") {
    assertEquals(
      selected("Threads*", "Checks.throwing body"),
      Seq("Threads.counter per thread", "Threads.shared counter", "Checks.throwing body"),
    )
  }

  test("a bare command line means the defaults") {
    assertEquals(Options.parse(Array()), Right(Options()))
  }

  test("flags and patterns are read") {
    assertEquals(
      Options.parse(Array("-f", "Basics*", "-f", "!*element", "--no-color", "--compact")),
      Right(Options(Seq("Basics*", "!*element"), color = Some(false), detailed = Some(false))),
    )
    assertEquals(
      Options.parse(Array("--color", "--detailed")),
      Right(Options(color = Some(true), detailed = Some(true))),
    )
  }

  test("opposed flags are refused") {
    assertEquals(
      Options.parse(Array("--color", "--no-color")),
      Left(Options.Invalid("--color and --no-color contradict each other")),
    )
  }

  test("a results file is named by --json") {
    assertEquals(Options.parse(Array("--json", "out/results.json")), Right(Options(json = Some("out/results.json"))))
  }

  test("a cache is named by --cache, turned off by --no-cache, and the later of two wins") {
    assertEquals(Options.parse(Array("--cache", "a")).map(_.cache), Right(Some("a")))
    assertEquals(Options.parse(Array("--cache", "a", "--cache", "b")).map(_.cache), Right(Some("b")))
    assertEquals(Options.parse(Array("--no-cache", "--cache", "a")).map(_.cache), Right(None))
    assertEquals(Options.parse(Array("--cache", "a", "--no-cache")).map(_.cache), Right(None))
  }

  test("baselines are named plainly and kept in the cache") {
    assertEquals(
      Options
        .parse(Array("--cache", "c", "--save-baseline", "main", "--baseline", "v0.1.0"))
        .map(o => (o.saveBaseline, o.baseline)),
      Right((Some("main"), Some("v0.1.0"))),
    )
    assert(Options.parse(Array("--cache", "c", "--baseline", "../escape")).isLeft)
    assert(Options.parse(Array("--cache", "c", "--save-baseline", ".hidden")).isLeft)
    assert(Options.parse(Array("--baseline", "main")).isLeft)
    assert(Options.parse(Array("--cache", "c", "--no-cache", "--save-baseline", "main")).isLeft)
  }

  test("the noise margin defaults to five percent and must be a percentage") {
    assertEquals(Options.parse(Array()).map(_.noisePct), Right(5.0))
    assertEquals(Options.parse(Array("--noise", "12.5")).map(_.noisePct), Right(12.5))
    assert(Options.parse(Array("--noise", "-1")).isLeft)
  }

  test("an unknown flag is refused, as invalid rather than as help") {
    Options.parse(Array("--compcat")) match {
      case Left(Options.Invalid(text)) => assert(text.contains("--compcat"), text)
      case other => fail(s"expected an invalid refusal, got $other")
    }
  }

  test("help is asked for, not failed at") {
    val help = Options.parse(Array("--help")) match {
      case Left(Options.Help(text)) => text
      case other => fail(s"expected help, got $other")
    }
    println(help)
    assert(help.contains("sbench"), help)
    assert(help.contains("--no-color"), help)
    assert(help.contains("--help"), help)
  }

  test("help outweighs what it is asked alongside") {
    assertEquals(Options.parse(Array("--color", "--no-color", "--help")), Options.parse(Array("--help")))
  }

  test("exclusion wins over everything else") {
    assertEquals(selected("Threads*", "!*shared*"), Seq("Threads.counter per thread"))
    assertEquals(selected("!Threads*"), OptionsSuite.names.filterNot(_.startsWith("Threads.")))
  }
}

object OptionsSuite {

  private val names = Seq(
    "Basics.sum of 1M ints",
    "Basics.sum of 1M ints, per element",
    "Basics.sum (1M)",
    "Threads.counter per thread",
    "Threads.shared counter",
    "Checks.wrong expectation",
    "Checks.throwing body",
  )
}
