package scheduler.planners

import config.OneDayConfig
import dto.datetime.TimeInterval
import scheduler.{DaysContainer, ReserveInterval, ReserveKind, ScheduleOperations}

import java.time.LocalDate

object ReservePlanner:
  def addReserves(
                   container: DaysContainer,
                   config: OneDayConfig
                 ): DaysContainer =
    val daily = container.daysWithPlans.keys.toSeq.sorted.foldLeft(container) {
      (current, date) =>
        val day = current.daysWithPlans(date)
        if day.isReserved then
          current
        else
          val (updated, placed) = addReserve(
            current,
            date,
            config.dailyReserveMinutes,
            config,
            ReserveKind.Daily
          )
          if placed < config.dailyReserveMinutes then
            updated.copy(
              reserveWarnings = updated.reserveWarnings :+
                s"Daily reserve could not be placed on $date"
            )
          else
            updated
    }

    if config.periodReserveMinutes <= 0 ||
      daily.daysWithPlans.isEmpty
    then
      daily
    else
      var result = daily
      var remaining = config.periodReserveMinutes
      val dates = daily.daysWithPlans.toSeq
        .filterNot { case (_, day) => day.isReserved }
        .map(_._1)
        .sorted
        .reverse

      dates.zipWithIndex.foreach { case (date, index) =>
        if remaining > 0 then
          val daysLeft = dates.size - index
          val requested = (remaining + daysLeft - 1) / daysLeft
          val (updated, placed) = addReserve(
            result,
            date,
            requested,
            config,
            ReserveKind.Period
          )
          result = updated
          remaining = remaining - placed
      }

      if remaining > 0 then
        result.copy(
          reserveWarnings = result.reserveWarnings :+
            s"Period reserve could not be placed completely: $remaining minutes missing"
        )
      else
        result

  private def addReserve(
                         container: DaysContainer,
                         date: LocalDate,
                         reserveMinutes: Int,
                         config: OneDayConfig,
                         kind: ReserveKind
                       ): (DaysContainer, Int) =
    if reserveMinutes <= 0 then
      (container, 0)
    else
      val day = container.daysWithPlans(date)
      val free = ScheduleOperations
        .findFreeIntervals(day, config, includeReserve = true)
        .sortBy(_.endTime)
        .reverse
        .find(_.minutes >= reserveMinutes)

      free match
        case None => (container, 0)
        case Some(interval) =>
          val reserve = TimeInterval(
            interval.endTime.minusMinutes(reserveMinutes),
            interval.endTime
          )
          val updated = day.copy(
            reserveIntervals =
              day.reserveIntervals :+ ReserveInterval(reserve, kind)
          )
          (
            container.copy(
              daysWithPlans = container.daysWithPlans + (date -> updated)
            ),
            reserveMinutes
          )
