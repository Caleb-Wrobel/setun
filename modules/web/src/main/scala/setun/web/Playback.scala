package setun.web

/** Which way a run plays. */
enum Direction:
  case Forward, Backward

/** How fast a run plays. The page is drawn at most `MaxTicks` times a
  * second; to go faster than that, each tick takes several steps.
  */
enum Speed(val stepsPerSecond: Int):
  case Slowest extends Speed(1)
  case Normal extends Speed(4)
  case Fast extends Speed(20)
  case Faster extends Speed(100)
  case Fastest extends Speed(1000)

  def ticksPerSecond: Int = math.min(stepsPerSecond, Speed.MaxTicks)
  def millisPerTick: Int = 1000 / ticksPerSecond
  def stepsPerTick: Int = stepsPerSecond / ticksPerSecond

object Speed:
  val MaxTicks = 20
