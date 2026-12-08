package app.services

import app.AppState
import dto.{DivideAbilities, MissionPriority}
import dto.task.{Task, TaskState}

import java.time.LocalDate
import scala.concurrent.duration.{Duration, FiniteDuration}

object TaskEditor:
  def editDuration(state: AppState, name: String, duration: FiniteDuration) =
    if duration <= Duration.Zero then Left("Task duration must be positive")
    else
      find(state, name) match
        case None => Left(s"Task not found: $name")
        case Some(task) if duration < task.timeSpent =>
          Left("Task duration cannot be less than completed time")
        case Some(task) =>
          val taskState =
            if duration == task.timeSpent then TaskState.Done
            else if task.timeSpent > Duration.Zero then TaskState.InProgress
            else TaskState.Planned
          Right(update(state, task, _.copy(
            duration = duration,
            taskState = taskState
          )))

  def editDescription(state: AppState, name: String, description: String) =
    updateFound(state, name, "Task") { task =>
      task.copy(task = task.task.copy(description = description))
    }

  def editStartDate(state: AppState, name: String, date: LocalDate) =
    find(state, name) match
      case None => Left(s"Task not found: $name")
      case Some(task) if date.isAfter(task.date.endDate) =>
        Left("Task start date cannot be after deadline")
      case Some(task) =>
        Right(update(state, task, _.copy(date = task.date.copy(startDate = date))))

  def editDivision(
                   state: AppState,
                   name: String,
                   divisible: Boolean,
                   minBlock: FiniteDuration
                 ) =
    if minBlock < Duration.Zero then Left("Minimum block cannot be negative")
    else
      updateFound(state, name, "Task") { task =>
        task.copy(
          divideAbilities = DivideAbilities(
            divisible,
            if divisible then minBlock else Duration.Zero
          )
        )
      }

  def editPriority(state: AppState, name: String, priority: MissionPriority) =
    updateFound(state, name, "Task")(_.copy(priority = priority))

  def editEndDate(state: AppState, name: String, date: LocalDate) =
    find(state, name) match
      case None => Left(s"Task not found: $name")
      case Some(task) if date.isBefore(task.date.startDate) =>
        Left("Deadline cannot be before task start date")
      case Some(task) =>
        val taskState =
          if task.timeSpent > Duration.Zero then TaskState.InProgress
          else TaskState.Planned
        Right(update(state, task, _.copy(
          date = task.date.copy(endDate = date),
          taskState = taskState
        )))

  def cancel(state: AppState, name: String) =
    updateFound(state, name, "Task")(_.copy(taskState = TaskState.Cancelled))

  def refreshStates(state: AppState, today: LocalDate): AppState =
    state.copy(
      missions = state.missions.map {
        case task: Task if task.taskState != TaskState.Cancelled =>
          val taskState =
            if task.remainingTime <= Duration.Zero then TaskState.Done
            else if task.date.endDate.isBefore(today) then TaskState.Expired
            else if task.timeSpent > Duration.Zero then TaskState.InProgress
            else TaskState.Planned
          task.copy(taskState = taskState)
        case mission => mission
      }
    )

  def editReserve(state: AppState, name: String, allowed: Boolean) =
    updateFound(state, name, "Task")(_.copy(useReserve = allowed))

  private def find(state: AppState, name: String): Option[Task] =
    state.missions.collectFirst {
      case task: Task if task.task.name.equalsIgnoreCase(name) => task
    }

  private def update(
                     state: AppState,
                     task: Task,
                     change: Task => Task
                   ): AppState =
    state.copy(
      missions = state.missions.map {
        case current: Task if current.task.id == task.task.id => change(current)
        case mission => mission
      },
      plan = None
    )

  private def updateFound(
                          state: AppState,
                          name: String,
                          kind: String
                        )(
                          change: Task => Task
                        ): Either[String, AppState] =
    find(state, name) match
      case None => Left(s"$kind not found: $name")
      case Some(task) => Right(update(state, task, change))
