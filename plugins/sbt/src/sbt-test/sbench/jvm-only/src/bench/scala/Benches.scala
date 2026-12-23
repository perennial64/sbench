import scala.concurrent.duration.DurationInt

import sbench.Bench
import sbench.Input
import sbench.Suite

// Sees test classes, since benchmarks build on top of tests
object Passing extends Suite {
  bench("add", warmup = 0.millis, samples = 2, batch = Bench.Batch.Fixed(1)) {
    for (seed <- Input.perTrial(1)) yield {
      if (!sys.props.contains("sbench.forked")) throw new IllegalStateException("not forked")
      Helpers.ran("passing")
      seed + 1
    }
  }
}

object Failing extends Suite {
  bench("throws", warmup = 0.millis, samples = 2, batch = Bench.Batch.Fixed(1)) {
    for (seed <- Input.perTrial(1)) yield {
      if (seed > 0) throw new IllegalStateException("fails on purpose")
      seed
    }
  }
}
