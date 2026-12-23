package sbench.examples

import scala.concurrent.duration.DurationInt

import sbench.Input

/** Demonstration of basic benchmark use cases. */
object Basics extends sbench.Suite {

  /** A name and a body is all a benchmark needs, everything else defaulting to
    * what suits the platform. A body far too short to time on its own, as this
    * one is, gets batched automatically and the cost of one is reported.
    */
  bench("xorshift mix") {
    for {
      // Inputs are declared in a for comprehension. This one is built once
      // and shared by every invocation.
      //
      // Taking state as a parameter rather than closing over it keeps the
      // compiler from folding it into a constant, and composes when a body
      // needs several inputs rebuilt at different rates.
      seed <- Input.perTrial(123456789)
    } yield {
      // The timed body is the yield.
      var x = seed
      x ^= x << 13
      x ^= x >>> 17
      x ^= x << 5
      x
    }
  }

  /** Warmup is how long to rerun the body before measuring, to let the JIT and
    * the caches settle: 3 seconds on the JVM, 1 second on JS and 250 millis on
    * Native (branch predictors, static initializers). Samples are how many
    * timed measurements to keep, 30 by default, each covering a batch of
    * invocations rather than a single one.
    *
    * Raising either trades a longer run for a steadier result: more samples
    * narrow the interval, and a longer warmup gives a JIT room on code that is
    * slow to settle. Cutting them may show up as noise and outliers instead.
    */
  bench("sum of 1M ints", warmup = 5.seconds, samples = 50) {
    for { numbers <- Input.perTrial(Array.range(0, 1_000_000)) } yield numbers.sum
  }
}
