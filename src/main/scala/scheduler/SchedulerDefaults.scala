package scheduler

import config.OneDayConfig

import java.time.LocalTime

object SchedulerDefaults:
  val config: OneDayConfig = OneDayConfig(
    LocalTime.of(7, 0),
    LocalTime.of(23, 30),
    6,
    30,
    180,
    120,
    20,
    60,
    1
  )

  val priorityRanks: Map[String, Int] = Map(
    "low" -> 1,
    "normal" -> 2,
    "high" -> 3,
    "critical" -> 4
  )
