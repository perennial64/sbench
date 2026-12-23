import java.io.File

import scala.concurrent.duration.DurationInt

import sbench.Bench
import sbench.Input
import sbench.Suite

/** Fails if a benchmark of another project runs at the same time. */
object Alone extends Suite {
  bench("holds the machine", warmup = 0.millis, samples = 3, batch = Bench.Batch.Fixed(1)) {
    for (seed <- Input.perTrial(1)) yield {
      val lock = new File(sys.env("SBENCH_LOCK"))
      if (!lock.createNewFile()) throw new IllegalStateException("another benchmark is running")
      try Thread.sleep(300)
      finally lock.delete()
      seed
    }
  }
}
