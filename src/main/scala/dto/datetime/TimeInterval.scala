package dto.datetime

import java.time.LocalTime

case class TimeInterval(
                           startTime: LocalTime, 
                           endTime: LocalTime,
                           allowCrossingMidnight: Boolean = false
                         ):
  /**
   * Обычный интервал заканчивается в тот же день.
   * Если конец раньше начала, интервал переходит через полночь.
   */
  def crossesMidnight: Boolean =
    allowCrossingMidnight && endTime.isBefore(startTime)

  def minutes: Long =
    java.time.Duration.between(startTime, endTime).toMinutes +
      (if crossesMidnight then 24 * 60 else 0)

  def isValid: Boolean =
    startTime != endTime &&
      (endTime.isAfter(startTime) || allowCrossingMidnight)

