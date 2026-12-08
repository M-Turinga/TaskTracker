package presentation

import scala.concurrent.duration.FiniteDuration

object DurationFormatter:
  def format(duration: FiniteDuration): String =
    formatMinutes(duration.toMinutes)

  def formatMinutes(totalMinutes: Long): String =
    val hours = totalMinutes / 60
    val minutes = totalMinutes % 60

    if hours > 0 && minutes > 0 then
      s"${hours}h ${minutes}m"
    else if hours > 0 then
      s"${hours}h"
    else
      s"${minutes}m"
