package scheduler.planners

import config.OneDayConfig
import dto.busy.Busy
import dto.datetime.MissionTime
import dto.routine.Routine
import scheduler.{DaysContainer, ScheduleOperations, SchedulerDefaults}

object FixedMissionPlanner:
  def planBusies(
                  alreadyPlanned: DaysContainer,
                  busies: Seq[Busy]
                ): DaysContainer =
    busies.foldLeft(alreadyPlanned) { (container, busy) =>
      if container.daysWithPlans
          .get(busy.date.startDate)
          .exists(!_.isReserved)
      then
        ScheduleOperations.addInterval(
          container,
          busy.date.startDate,
          busy.concreteTime,
          busy
        )
      else
        container
    }

  def planRoutines(
                    alreadyPlanned: DaysContainer,
                    routines: Seq[Routine]
                  ): DaysContainer =
    planRoutines(alreadyPlanned, routines, SchedulerDefaults.config)

  def planRoutines(
                   alreadyPlanned: DaysContainer,
                   routines: Seq[Routine],
                   config: OneDayConfig
                 ): DaysContainer =
    routines
      .filterNot(_.temporarilyDisabled)
      .foldLeft(alreadyPlanned) { (container, routine) =>
        container.daysWithPlans.toSeq.foldLeft(container) {
          (currentContainer, entry) =>
            val dayDate = entry._1
            val day = currentContainer.daysWithPlans(dayDate)

            if !day.isReserved &&
              routine.date.contains(dayDate) &&
              routine.daysOfWeek.contains(dayDate.getDayOfWeek)
            then
              routine.time match
                case MissionTime.FixedInterval(interval) =>
                  ScheduleOperations.addInterval(
                    currentContainer,
                    dayDate,
                    interval,
                    routine
                  )

                case MissionTime.Duration(duration) =>
                  val free = ScheduleOperations.findFreeIntervals(
                    day,
                    config,
                    routine.allowedWindow
                  )
                  var result = currentContainer
                  var remaining = duration.toMinutes

                  free.foreach { interval =>
                    if remaining > 0 then
                      val blockMinutes = remaining
                        .min(interval.minutes)
                        .min(config.maximumTaskBlockMinutes)
                      val minBlock = routine.divideAbilities.minBlockHours.toMinutes
                      val enoughForBlock =
                        blockMinutes >= minBlock || blockMinutes == remaining

                      if enoughForBlock && blockMinutes > 0 then
                        result = ScheduleOperations.addInterval(
                          result,
                          dayDate,
                          ScheduleOperations.makeInterval(interval.startTime, blockMinutes),
                          routine
                        )
                        remaining = remaining - blockMinutes

                  }
                  val unplacedMinutes = remaining
                  if unplacedMinutes > 0 then
                    result = result.copy(
                      reserveWarnings =
                        result.reserveWarnings :+
                          s"Routine '${routine.name}' could not be " +
                          s"placed completely on $dayDate: " +
                          s"$unplacedMinutes minutes missing"
                    )
                  result
            else
              currentContainer
        }
      }
