import scala.concurrent.duration.DurationInt

import sbench.Bench
import sbench.Input
import sbench.Suite

/** Fails unless the platform built benchmarks the way they are meant to run. */
object Built extends Suite {
  bench("as meant", warmup = 0.millis, samples = 2, batch = Bench.Batch.Fixed(1)) {
    for (seed <- Input.perTrial(1)) yield {
      Check.built().foreach(problem => throw new IllegalStateException(problem))
      seed + 1
    }
  }
}

object Second extends Suite {
  bench("also runs", warmup = 0.millis, samples = 2, batch = Bench.Batch.Fixed(1)) {
    for (seed <- Input.perTrial(2)) yield seed * 2
  }
}
