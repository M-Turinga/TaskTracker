package scheduler

import config.OneDayConfig
import dto.SimpleMission
import dto.busy.Busy
import dto.datetime.{DateInterval, TimeInterval}
import dto.task.Task
import scheduler.{DaysContainer, MissionInterval, ScheduleOperations, SchedulerDefaults}

import java.util.UUID

object TaskPlanner:
  private val defaultConfig = SchedulerDefaults.config
  private val defaultPriorityRanks = SchedulerDefaults.priorityRanks

  private def priorityRank(
                           priority: dto.MissionPriority,
                           priorities: Map[String, Int]
                         ): Int =
    priorities
      .get(priority.value)
      .orElse(defaultPriorityRanks.get(priority.value))
      .getOrElse(0)

  private def availableMinutesForTask(
                                      container: DaysContainer,
                                      task: Task,
                                      config: OneDayConfig
                                    ): Long =
    val effectiveEndDate =
      task.date.endDate.minusDays(config.deadlineReserveDays)
    val dailyLimit = config.maximumTaskHoursPerDay.toLong * 60

    container.daysWithPlans.toSeq
      .filter { case (date, day) =>
        !day.isReserved &&
          task.date.contains(date) &&
          !date.isAfter(effectiveEndDate)
      }
      .map { case (_, day) =>
        val freeMinutes = ScheduleOperations.findFreeIntervals(
          day,
          config,
          includeReserve = !task.useReserve
        )
          .map(_.minutes)
          .sum
        val alreadyScheduled = ScheduleOperations.taskMinutes(day)
        freeMinutes.min((dailyLimit - alreadyScheduled).max(0))
      }
      .sum

  def planTasks(
                  container: DaysContainer,
                  missions: Missions
                ): DaysContainer = {
    planTasks(container, missions, defaultConfig)
  }

  def planTasks(
                 container: DaysContainer,
                 missions: Missions,
                 config: OneDayConfig
               ): DaysContainer =
    planTasks(container, missions, config, "early")

  def planTasks(
                  container: DaysContainer,
                  missions: Missions,
                  config: OneDayConfig,
                  planningMode: String,
                  priorities: Map[String, Int] = defaultPriorityRanks
                ): DaysContainer =
    missions
      .collect { case task: Task => task }
      .sortBy { task =>
        val available = availableMinutesForTask(container, task, config)
        val slack = available - task.remainingTime.toMinutes

        (
          task.date.endDate,
           -priorityRank(task.priority, priorities),
          slack,
          task.task.createdAt
        )
      }
      .foldLeft(container) { (currentContainer, task) =>
        var result = currentContainer
        var remaining = task.remainingTime.toMinutes
        val effectiveEndDate =
          task.date.endDate.minusDays(config.deadlineReserveDays)

        val balanced = planningMode == "balanced"
        var noProgress = false

        while remaining > 0 && !noProgress do
          val eligibleDays = result.daysWithPlans.toSeq
            .filter { case (date, day) =>
              !day.isReserved &&
                task.date.contains(date) &&
                !date.isAfter(effectiveEndDate) &&
                ScheduleOperations.taskMinutes(day) <
                  config.maximumTaskHoursPerDay.toLong * 60 &&
                ScheduleOperations.findFreeIntervals(
                  day,
                  config,
                  includeReserve = false
                ).nonEmpty
            }
            .sortBy { case (date, day) =>
              if balanced then
                (ScheduleOperations.taskMinutes(day), date)
              else
                (0L, date)
            }

          if eligibleDays.isEmpty then
            noProgress = true
          else
            val dayDate = eligibleDays.head._1
            val day = eligibleDays.head._2
            val remainingBeforeDay = remaining
            var blocksPlacedOnDay = 0

            if remaining > 0 &&
              !day.isReserved &&
              task.date.contains(dayDate) &&
              !dayDate.isAfter(effectiveEndDate)
            then
              val reservedBefore =
                result.daysWithPlans(dayDate).reserveIntervals

              if task.useReserve then
                val reserveFreeDay = result.daysWithPlans(dayDate)
                  .copy(reserveIntervals = Seq.empty)
                result = result.copy(
                  daysWithPlans =
                    result.daysWithPlans + (dayDate -> reserveFreeDay)
                )

              val free = ScheduleOperations.findFreeIntervals(
                result.daysWithPlans(dayDate),
                config,
                includeReserve = false
              )

                   free.foreach { interval =>
                var currentStart = interval.startTime

                while remaining > 0 &&
                  currentStart.isBefore(interval.endTime) &&
                  (!balanced || blocksPlacedOnDay == 0)
                do
                  val freeMinutes = TimeInterval(
                    currentStart,
                    interval.endTime,
                    interval.allowCrossingMidnight
                  ).minutes
                  val alreadyScheduled = ScheduleOperations.taskMinutes(
                    result.daysWithPlans(dayDate)
                  )
                   val dailyLimit =
                     config.maximumTaskHoursPerDay.toLong * 60
                  val availableForTask =
                    (dailyLimit - alreadyScheduled).max(0)
                  val availableMinutes =
                    freeMinutes.min(availableForTask)
                  val blockMinutes =
                    if task.divideAbilities.divisible then
                      remaining
                        .min(availableMinutes)
                        .min(config.maximumTaskBlockMinutes)
                        .min(config.breakAfterMinutes)
                    else
                      remaining

                  val enoughForBlock =
                    blockMinutes >= task.divideAbilities.minBlockHours.toMinutes ||
                      blockMinutes == remaining

                  if enoughForBlock &&
                    blockMinutes > 0 &&
                    (task.divideAbilities.divisible ||
                      (freeMinutes >= remaining &&
                        availableForTask >= remaining))
                  then
                    val taskInterval = ScheduleOperations.makeInterval(
                      currentStart,
                      blockMinutes
                    )
                    result = ScheduleOperations.addInterval(
                      result,
                      dayDate,
                      taskInterval,
                      task
                    )

                    val breakEnd = taskInterval.endTime
                      .plusMinutes(config.breakDurationMinutes)

                    if blockMinutes >= config.breakAfterMinutes &&
                      !breakEnd.isAfter(interval.endTime)
                    then
                      val breakMission = Busy(
                        SimpleMission(
                          UUID.randomUUID(),
                          "Automatic break",
                          ""
                        ),
                        DateInterval(dayDate),
                        TimeInterval(taskInterval.endTime, breakEnd)
                      )
                      result = ScheduleOperations.addInterval(
                        result,
                        dayDate,
                        TimeInterval(taskInterval.endTime, breakEnd),
                        breakMission
                      )
                      currentStart = breakEnd
                    else
                      currentStart = taskInterval.endTime

                    remaining = remaining - blockMinutes
                    blocksPlacedOnDay = blocksPlacedOnDay + 1
                  else
                    currentStart = interval.endTime
              }

              if task.useReserve then
                val taskIntervals = result.daysWithPlans(dayDate).intervals
                  .filter {
                    case MissionInterval(plannedTask, _) =>
                      plannedTask match
                        case planned: Task =>
                          planned.task.id == task.task.id
                        case _ =>
                          false
                  }
                  .map(_.time)
                val stillReserved = reservedBefore.filterNot { reserve =>
                   taskIntervals.exists(
                     ScheduleOperations.overlaps(reserve.time, _)
                   )
                }
                val updatedDay = result.daysWithPlans(dayDate)
                  .copy(reserveIntervals = stillReserved)
                result = result.copy(
                  daysWithPlans =
                    result.daysWithPlans + (dayDate -> updatedDay)
                )
            if remaining == remainingBeforeDay then
              noProgress = true

        result
      }

