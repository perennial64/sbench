import scala.concurrent.duration.DurationInt

import sbench.Bench
import sbench.Input
import sbench.Suite

object Passing extends Suite {
  bench("add", warmup = 0.millis, samples = 2, batch = Bench.Batch.Fixed(1)) {
    for (seed <- Input.perTrial(1)) yield {
      if (!sys.props.contains("sbench.forked")) throw new IllegalStateException("not forked")
      val marker = new java.io.File(sys.props("sbench.markers"), "ran-passing")
      marker.getParentFile.mkdirs()
      marker.createNewFile()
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
