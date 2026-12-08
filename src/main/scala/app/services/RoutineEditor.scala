package app.services

import app.AppState
import dto.datetime.DateInterval
import dto.routine.Routine

import java.time.{DayOfWeek, LocalDate}

object RoutineEditor:
  def editDisabled(state: AppState, name: String, disabled: Boolean) =
    updateFound(state, name)(_.copy(temporarilyDisabled = disabled))

  def editDays(
               state: AppState,
               name: String,
               days: Set[DayOfWeek]
             ) =
    updateFound(state, name)(_.copy(daysOfWeek = days))

  def editDescription(state: AppState, name: String, description: String) =
    updateFound(state, name) { routine =>
      routine.copy(task = routine.task.copy(description = description))
    }

  def editPeriod(
                 state: AppState,
                 name: String,
                 start: LocalDate,
                 end: LocalDate
               ) =
    if start.isAfter(end) then
      Left("Routine start date cannot be after end date")
    else
      updateFound(state, name)(_.copy(date = DateInterval(start, end)))

  private def updateFound(
                          state: AppState,
                          name: String
                        )(
                          change: Routine => Routine
                        ): Either[String, AppState] =
    val found = state.missions.exists {
      case routine: Routine => routine.name.equalsIgnoreCase(name)
      case _ => false
    }
    if !found then
      Left(s"Routine not found: $name")
    else
      Right(state.copy(
        missions = state.missions.map {
          case routine: Routine if routine.name.equalsIgnoreCase(name) =>
            change(routine)
          case mission =>
            mission
        },
        plan = None
      ))
