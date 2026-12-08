package app.services

import app.{AppState, ProgressRecord}
import dto.task.{Task, TaskState}
import scheduler.{DaysContainer, MissionInterval}

import java.time.LocalDateTime
import scala.concurrent.duration.{Duration, FiniteDuration}

object ProgressService:
  def updateTaskProgress(
                         state: AppState,
                         taskName: String,
                         addedTime: FiniteDuration
                       ): Either[String, AppState] =
    if addedTime <= Duration.Zero then
      Left("Progress must be positive")
    else
      state.missions.collectFirst {
        case task: Task if task.task.name.equalsIgnoreCase(taskName) => task
      } match
        case None =>
          Left(s"Task not found: $taskName")

        case Some(task) =>
          val newTimeSpent = task.timeSpent + addedTime

          if newTimeSpent > task.duration then
            Left("Completed time cannot be greater than task duration")
          else
            state.plan match
              case None =>
                Left("Build the plan before recording progress")
              case Some(currentPlan) =>
                val now = LocalDateTime.now()
                val previousCompleted = state.progressHistory
                  .filter(_.taskId == task.task.id)
                  .groupBy(record =>
                    (record.date, record.startTime, record.endTime)
                  )
                  .view
                  .mapValues(_.map(_.completedMinutes).sum)
                  .toMap

                val pastBlocks = currentPlan.daysWithPlans.toSeq
                  .sortBy(_._1)
                  .flatMap { case (date, day) =>
                    day.intervals.collect {
                      case MissionInterval(plannedTask: Task, interval)
                          if plannedTask.task.id == task.task.id &&
                            !LocalDateTime.of(
                              date,
                              interval.endTime
                            ).isAfter(now) =>
                        (date, interval)
                    }
                  }
                  .sortBy { case (date, interval) =>
                    (date, interval.startTime)
                  }

                val availableMinutes = pastBlocks.map {
                  case (date, interval) =>
                    val total = interval.minutes
                    val done = previousCompleted.getOrElse(
                      (date, interval.startTime, interval.endTime),
                      0L
                    )
                    (date, interval, (total - done).max(0))
                }

                var remainingToAdd = addedTime.toMinutes
                val records = availableMinutes.flatMap {
                  case (date, interval, available) =>
                    if remainingToAdd <= 0 || available <= 0 then
                      None
                    else
                      val completed = remainingToAdd.min(available)
                      remainingToAdd = remainingToAdd - completed
                      Some(
                        ProgressRecord(
                          task.task.id,
                          task.task.name,
                          Duration(completed, "minutes"),
                          now,
                          date,
                          interval.startTime,
                          interval.endTime,
                          completed
                        )
                      )
                }

                val additionalRecord =
                  if remainingToAdd > 0 then
                    Seq(
                      ProgressRecord(
                        task.task.id,
                        task.task.name,
                        Duration(remainingToAdd, "minutes"),
                        now
                      )
                    )
                  else
                    Seq.empty

                val newState =
                  if newTimeSpent == task.duration then TaskState.Done
                  else TaskState.InProgress
                val updatedMissions = state.missions.map {
                  case current: Task if current.task.id == task.task.id =>
                    current.copy(
                      timeSpent = newTimeSpent,
                      taskState = newState
                    )
                  case mission =>
                    mission
                }
                val updatedTask = updatedMissions.collectFirst {
                  case updated: Task if updated.task.id == task.task.id =>
                    updated
                }.get

                val updatedState = state.copy(
                  missions = updatedMissions,
                  plan = state.plan.map(updatePlanTask(_, updatedTask)),
                  progressHistory =
                    state.progressHistory ++ records ++ additionalRecord
                )

                PlanningService.rebuildPlan(updatedState)

  private def updatePlanTask(
                             currentPlan: DaysContainer,
                             updatedTask: Task
                           ): DaysContainer =
    currentPlan.copy(
      daysWithPlans = currentPlan.daysWithPlans.map { case (date, day) =>
        date -> day.copy(
          intervals = day.intervals.map {
            case interval @ MissionInterval(plannedTask: Task, _)
                if plannedTask.task.id == updatedTask.task.id =>
              interval.copy(mission = updatedTask)
            case interval =>
              interval
          }
        )
      }
    )
