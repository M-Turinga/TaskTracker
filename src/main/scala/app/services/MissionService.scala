package app.services

import app.{AppState, DefaultRoutines}
import dto.ISchedulableMission
import dto.busy.Busy
import dto.routine.Routine
import dto.task.Task

object MissionService:
  def addMissionChecked(
                        state: AppState,
                        mission: ISchedulableMission
                      ): Either[String, AppState] =
    val name = mission.name
    if hasMissionName(state, name) then
      Left(s"Mission already exists: $name")
    else
      Right(addMission(state, mission))

  def addMission(state: AppState, mission: ISchedulableMission): AppState =
    mission match
      case busy: Busy =>
        val hasConflict =
          state.plan.exists(BusyConflictService.conflictsWithPlan(busy, _))
        val updatedWarnings =
          if hasConflict then
            state.warnings :+
              s"Busy interval '${busy.task.name}' conflicts with the current plan. Rebuild is required."
          else
            state.warnings

        state.copy(
          missions = state.missions :+ mission,
          plan = if hasConflict then state.plan else None,
          warnings = updatedWarnings
        )
      case _ =>
        state.copy(
          missions = state.missions :+ mission,
          plan = None
        )

  def addDefaultRoutines(state: AppState): AppState =
    DefaultRoutines.create(state.config).foldLeft(state) {
      (currentState, routine) =>
        if currentState.missions.exists {
          case existing: Routine =>
            existing.task.name.equalsIgnoreCase(routine.task.name)
          case _ =>
            false
        } then
          currentState
        else
          addMission(currentState, routine)
    }

  def removeMission(
                   state: AppState,
                   name: String
                 ): Either[String, AppState] =
    val remaining = state.missions.filterNot(
      _.name.equalsIgnoreCase(name)
    )

    if remaining.size == state.missions.size then
      Left(s"Mission not found: $name")
    else
      Right(state.copy(missions = remaining, plan = None))

  def renameMission(
                   state: AppState,
                   oldName: String,
                   newName: String
                 ): Either[String, AppState] =
    if newName.trim.isEmpty then
      Left("New name cannot be empty")
    else if hasMissionName(state, newName) then
      Left(s"Mission already exists: $newName")
    else
      var found = false
      val updated = state.missions.map {
        case task: Task if task.task.name.equalsIgnoreCase(oldName) =>
          found = true
          task.copy(task = task.task.copy(name = newName))
        case routine: Routine if routine.task.name.equalsIgnoreCase(oldName) =>
          found = true
          routine.copy(task = routine.task.copy(name = newName))
        case busy: Busy if busy.task.name.equalsIgnoreCase(oldName) =>
          found = true
          busy.copy(task = busy.task.copy(name = newName))
        case mission =>
          mission
      }

      if !found then
        Left(s"Mission not found: $oldName")
      else
        Right(state.copy(missions = updated, plan = None))

  private def hasMissionName(state: AppState, name: String): Boolean =
    state.missions.exists(_.name.equalsIgnoreCase(name))
