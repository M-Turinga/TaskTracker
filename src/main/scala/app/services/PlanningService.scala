package app.services

import app.AppState
import dto.datetime.{DateInterval, TimeInterval}
import dto.task.{Task, TaskState}
import scheduler.{DaysContainer, MissionInterval, ScheduledDay, Scheduler}

import java.time.LocalDate
import scala.concurrent.duration.Duration

object PlanningService:
  def buildPlan(
                state: AppState,
                period: DateInterval
              ): Either[String, AppState] =
    if !period.isValid then
      Left("Planning period is invalid")
    else
      val reservedDays = DaysContainer(
        state.unavailableDays.map { day =>
          day -> ScheduledDay(day, true, Seq.empty)
        }.toMap
      )
      val newPlan = Scheduler.schedule(
        state.missions,
        period,
        state.config.planning,
        Some(reservedDays),
        state.config.defaultPlanningMode,
        state.plan.map(completedPartOfPlan(state, _)),
        state.config.priorities
      )

      Scheduler.validate(
        newPlan,
        period,
        state.config.planning,
        state.missions
      ).flatMap { _ =>
        val updatedMissions = state.missions.map {
          case task: Task if task.taskState == TaskState.Cancelled =>
            task
          case task: Task =>
            val scheduledMinutes = scheduledMinutesForTask(newPlan, task)
            val newState =
              if task.remainingTime <= Duration.Zero then
                TaskState.Done
              else if task.date.endDate.isBefore(LocalDate.now()) then
                TaskState.Expired
              else if scheduledMinutes < task.remainingTime.toMinutes then
                TaskState.DisplacementError
              else if task.timeSpent > Duration.Zero then
                TaskState.InProgress
              else
                TaskState.Planned
            task.copy(taskState = newState)
          case mission =>
            mission
        }

        val reserveWarnings =
          if state.config.planning.deadlineReserveDays == 0 then
            Seq.empty
          else
            val withoutDeadlineReserve = Scheduler.schedule(
              state.missions,
              period,
              state.config.planning.copy(deadlineReserveDays = 0),
              Some(reservedDays),
              state.config.defaultPlanningMode,
              priorities = state.config.priorities
            )

            state.missions.collect { case task: Task => task }.flatMap { task =>
              val scheduledWithReserve = scheduledMinutesForTask(newPlan, task)
              val scheduledWithoutReserve =
                scheduledMinutesForTask(withoutDeadlineReserve, task)

              if scheduledWithReserve < task.remainingTime.toMinutes &&
                scheduledWithoutReserve >= task.remainingTime.toMinutes
              then
                Some(
                  s"Task '${task.task.name}' cannot be completed with " +
                    s"the deadline reserve. Use 'reserve ${task.task.name} on' " +
                    "to allow this task to use reserve."
                )
              else
                None
            }

        Right(state.copy(
          missions = updatedMissions,
          planningPeriod = Some(period),
          plan = Some(newPlan),
          warnings =
            state.warnings ++ newPlan.reserveWarnings ++ reserveWarnings
        ))
      }

  def rebuildPlan(state: AppState): Either[String, AppState] =
    state.planningPeriod match
      case None =>
        Left("Planning period has not been selected")
      case Some(period) =>
        buildPlan(state, period)

  def markDayUnavailable(state: AppState, day: LocalDate): AppState =
    val returned = state.plan.toSeq
      .flatMap(_.daysWithPlans.get(day).toSeq)
      .flatMap(_.intervals)
      .collect { case MissionInterval(task: Task, interval) =>
        val minutes = interval.minutes
        task.task.name -> minutes
      }

    val warning =
      if returned.isEmpty then
        s"Day $day marked unavailable. Cancelled blocks: 0. Returned time: 0 minutes."
      else
        val summary = returned
          .groupBy(_._1)
          .view
          .mapValues(_.map(_._2).sum)
          .toSeq
          .sortBy(_._1)
          .map { case (name, minutes) => s"$name: $minutes minutes" }
          .mkString(", ")
        val totalMinutes = returned.map(_._2).sum
        s"Day $day marked unavailable. " +
          s"Cancelled blocks: ${returned.size}. " +
          s"Returned time: $totalMinutes minutes. " +
          s"Tasks: $summary. Rebuild is required."

    state.copy(
      unavailableDays = state.unavailableDays + day,
      plan = None,
      warnings = state.warnings :+ warning
    )

  private def scheduledMinutesForTask(
                                      plan: DaysContainer,
                                      task: Task
                                    ): Long =
    plan.daysWithPlans.values
      .flatMap(_.intervals)
      .collect {
        case interval if interval.mission match
          case plannedTask: Task =>
            plannedTask.task.id == task.task.id
          case _ =>
            false
        =>
           interval.time.minutes
      }
      .sum

  private def completedPartOfPlan(
                                  state: AppState,
                                  savedPlan: DaysContainer
                                ): DaysContainer =
    val completedByBlock = state.progressHistory
      .filter(_.completedMinutes > 0)
      .groupBy(record =>
        (
          record.taskId,
          record.date,
          record.startTime,
          record.endTime
        )
      )
      .view
      .mapValues(_.map(_.completedMinutes).sum)
      .toMap

    val preservedDays = savedPlan.daysWithPlans
      .filterNot { case (date, _) => state.unavailableDays.contains(date) }
      .map { case (date, day) =>
      val preserved = day.intervals.flatMap {
        case interval @ MissionInterval(task: Task, time) =>
          val completed = completedByBlock
            .get((task.task.id, date, time.startTime, time.endTime))
            .orElse(
              state.progressHistory
                .filter(record =>
                  record.taskId == task.task.id &&
                    record.date == date &&
                    record.startTime == time.startTime &&
                    !record.endTime.isBefore(time.endTime) &&
                    record.completedMinutes > 0
                )
                .map(_.completedMinutes)
                .reduceOption(_ + _)
            )
            .getOrElse(0L)

          if completed <= 0 then
            None
          else
            val keptMinutes = completed.min(time.minutes)
            Some(
              interval.copy(
                time = TimeInterval(
                  time.startTime,
                  time.startTime.plusMinutes(keptMinutes)
                )
              )
            )
        case _ =>
          None
      }

      date -> day.copy(
        intervals = preserved,
        reserveIntervals = Seq.empty
      )
    }

    DaysContainer(preservedDays)
