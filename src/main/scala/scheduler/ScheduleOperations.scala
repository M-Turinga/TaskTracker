package scheduler

import config.OneDayConfig
import dto.ISchedulableMission
import dto.datetime.{DateInterval, TimeInterval}

import java.time.{LocalDate, LocalTime}

object ScheduleOperations:
  def createDays(
                 period: DateInterval,
                 reservedDays: Option[DaysContainer]
               ): DaysContainer =
    var current = period.startDate
    var result = Map.empty[java.time.LocalDate, ScheduledDay]

    while !current.isAfter(period.endDate) do
      val reserved = reservedDays
        .flatMap(_.daysWithPlans.get(current))
        .exists(_.isReserved)
      result = result + (current -> ScheduledDay(current, reserved, Seq.empty))
      current = current.plusDays(1)

    DaysContainer(result)

  def mergePreserved(
                     container: DaysContainer,
                     preserved: Option[DaysContainer]
                   ): DaysContainer =
    preserved match
      case None =>
        container
      case Some(saved) =>
        saved.daysWithPlans.foldLeft(container) {
          case (current, (date, savedDay)) =>
            current.daysWithPlans.get(date) match
              case None =>
                current
              case Some(day) =>
                current.copy(
                  daysWithPlans =
                    current.daysWithPlans + (
                      date -> day.copy(
                        intervals = day.intervals ++ savedDay.intervals
                      )
                    )
                )
        }

  def overlaps(first: TimeInterval, second: TimeInterval): Boolean =
    val firstEnd =
      if first.crossesMidnight then first.endTime.toSecondOfDay + 24 * 60 * 60
      else first.endTime.toSecondOfDay
    val secondEnd =
      if second.crossesMidnight then second.endTime.toSecondOfDay + 24 * 60 * 60
      else second.endTime.toSecondOfDay

    first.startTime.toSecondOfDay < secondEnd &&
      second.startTime.toSecondOfDay < firstEnd

  def addInterval(
                   container: DaysContainer,
                   day: LocalDate,
                   interval: TimeInterval,
                   mission: ISchedulableMission
                 ): DaysContainer =
    if interval.crossesMidnight then
      val beforeMidnight = TimeInterval(
        interval.startTime,
        LocalTime.MIDNIGHT,
        allowCrossingMidnight = true
      )
      val afterMidnight = TimeInterval(
        LocalTime.MIDNIGHT,
        interval.endTime,
        allowCrossingMidnight = true
      )
      val firstPart = addIntervalDirect(container, day, beforeMidnight, mission)

      if interval.endTime == LocalTime.MIDNIGHT ||
        !container.daysWithPlans.contains(day.plusDays(1))
      then
        firstPart
      else
        addIntervalDirect(firstPart, day.plusDays(1), afterMidnight, mission)
    else
      addIntervalDirect(container, day, interval, mission)

  def occupied(
                day: ScheduledDay,
                includeReserve: Boolean = true
              ): Seq[TimeInterval] =
    day.intervals.map(_.time) ++
      (if includeReserve then day.reserveIntervals.map(_.time) else Seq.empty)

  def findFreeIntervals(
                        day: ScheduledDay,
                        config: OneDayConfig,
                        allowedWindow: Option[TimeInterval] = None,
                        includeReserve: Boolean = true
                      ): Seq[TimeInterval] =
    val windows = allowedWindow match
      case Some(window) if window.crossesMidnight =>
        Seq(
          (window.startTime, LocalTime.MIDNIGHT, true),
          (LocalTime.MIDNIGHT, window.endTime, false)
        )
      case Some(window) =>
        Seq((window.startTime, window.endTime, false))
      case None =>
        Seq((config.dayStart, config.dayEnd, false))

    windows.flatMap { case (windowStart, windowEnd, crossesMidnight) =>
      val sorted = occupied(day, includeReserve).sortBy(_.startTime)
      var current = windowStart
      var result = Seq.empty[TimeInterval]

      sorted.foreach { interval =>
        val intervalIsInThisWindow =
          interval.startTime.isBefore(windowEnd) ||
            (crossesMidnight && interval.startTime.isAfter(windowStart))

        if intervalIsInThisWindow then
          val clippedStart =
            if interval.startTime.isBefore(windowStart) then windowStart
            else interval.startTime
          val intervalEnd =
            if interval.crossesMidnight && crossesMidnight then windowEnd
            else interval.endTime
          val clippedEnd =
            if intervalEnd.isAfter(windowEnd) then windowEnd
            else intervalEnd

          if clippedStart.isBefore(windowEnd) &&
            clippedStart.isAfter(current)
          then
            result = result :+ TimeInterval(
              current,
              clippedStart,
              allowCrossingMidnight = crossesMidnight
            )

          if clippedEnd.isAfter(current) &&
            clippedEnd.isAfter(windowStart)
          then
            current = clippedEnd
      }

      if windowEnd.isAfter(current) then
        result = result :+ TimeInterval(
          current,
          windowEnd,
          allowCrossingMidnight = crossesMidnight
        )

      result
    }

  def taskMinutes(day: ScheduledDay): Long =
    day.intervals
      .filter(_.mission.isInstanceOf[dto.task.Task])
      .map(_.time.minutes)
      .sum

  def makeInterval(
                   start: LocalTime,
                   durationMinutes: Long
                 ): TimeInterval =
    TimeInterval(
      start,
      start.plusMinutes(durationMinutes),
      allowCrossingMidnight = start.plusMinutes(durationMinutes).isBefore(start)
    )

  private def addIntervalDirect(
                                container: DaysContainer,
                                day: LocalDate,
                                interval: TimeInterval,
                                mission: ISchedulableMission
                              ): DaysContainer =
    val scheduledDay = container.daysWithPlans.getOrElse(
      day,
      ScheduledDay(day, false, Seq.empty)
    )
    val updatedDay = scheduledDay.copy(
      intervals = scheduledDay.intervals :+ MissionInterval(mission, interval)
    )
    container.copy(daysWithPlans = container.daysWithPlans + (day -> updatedDay))
