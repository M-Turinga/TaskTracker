package app

import app.services.{
  BusyEditor,
  MissionService,
  PlanningService,
  ProgressService,
  RoutineEditor,
  TaskEditor
}
import config.AppConfig
import dto.{ISchedulableMission, MissionPriority}
import dto.datetime.DateInterval
import scheduler.DaysContainer

import java.time.{LocalDate, LocalTime}
import scala.concurrent.duration.FiniteDuration

/**
 * Все основные данные приложения, которые нужны между командами
 */
case class AppState(
                    config: AppConfig,
                    missions: Seq[ISchedulableMission] = Seq.empty,
                    planningPeriod: Option[DateInterval] = None,
                    plan: Option[DaysContainer] = None,
                    unavailableDays: Set[LocalDate] = Set.empty,
                    warnings: Seq[String] = Seq.empty,
                    progressHistory: Seq[ProgressRecord] = Seq.empty
                  ):

  def addMissionChecked(
                        mission: ISchedulableMission
                      ): Either[String, AppState] =
    MissionService.addMissionChecked(this, mission)

  def addMission(mission: ISchedulableMission): AppState =
    MissionService.addMissionChecked(this, mission).getOrElse(this)

  def addDefaultRoutines: AppState =
    MissionService.addDefaultRoutines(this)

  def removeMission(name: String): Either[String, AppState] =
    MissionService.removeMission(this, name)

  def renameMission(
                    oldName: String,
                    newName: String
                  ): Either[String, AppState] =
    MissionService.renameMission(this, oldName, newName)
  def editTaskDuration(
                       taskName: String,
                       newDuration: FiniteDuration
                     ): Either[String, AppState] =
    TaskEditor.editDuration(this, taskName, newDuration)

  def editTaskDescription(
                            taskName: String,
                            description: String
                          ): Either[String, AppState] =
    TaskEditor.editDescription(this, taskName, description)

  def editTaskStartDate(
                         taskName: String,
                         newStartDate: LocalDate
                       ): Either[String, AppState] =
    TaskEditor.editStartDate(this, taskName, newStartDate)

  def editTaskDivision(
                        taskName: String,
                        divisible: Boolean,
                        minBlock: FiniteDuration
                      ): Either[String, AppState] =
    TaskEditor.editDivision(this, taskName, divisible, minBlock)

  def editTaskPriority(
                       taskName: String,
                       newPriority: MissionPriority
                     ): Either[String, AppState] =
    TaskEditor.editPriority(this, taskName, newPriority)

  def editTaskEndDate(
                      taskName: String,
                      newEndDate: LocalDate
                    ): Either[String, AppState] =
    TaskEditor.editEndDate(this, taskName, newEndDate)

  def cancelTask(taskName: String): Either[String, AppState] =
    TaskEditor.cancel(this, taskName)

  def refreshTaskStates(today: LocalDate = LocalDate.now()): AppState =
    TaskEditor.refreshStates(this, today)

  def editTaskReserve(
                       taskName: String,
                       allowed: Boolean
                     ): Either[String, AppState] =
    TaskEditor.editReserve(this, taskName, allowed)

  def editRoutineDisabled(
                           routineName: String,
                           disabled: Boolean
                         ): Either[String, AppState] =
    RoutineEditor.editDisabled(this, routineName, disabled)

  def editRoutineDays(
                        routineName: String,
                        days: Set[java.time.DayOfWeek]
                      ): Either[String, AppState] =
    RoutineEditor.editDays(this, routineName, days)

  def editRoutineDescription(
                              routineName: String,
                              description: String
                            ): Either[String, AppState] =
    RoutineEditor.editDescription(this, routineName, description)

  def editRoutinePeriod(
                         routineName: String,
                         start: LocalDate,
                         end: LocalDate
                       ): Either[String, AppState] =
    RoutineEditor.editPeriod(this, routineName, start, end)
  def editBusyTime(
                   busyName: String,
                   start: LocalTime,
                   end: LocalTime,
                   allowCrossingMidnight: Boolean = false
                 ): Either[String, AppState] =
    BusyEditor.editTime(this, busyName, start, end, allowCrossingMidnight)

  def editBusyDate(
                    busyName: String,
                    date: LocalDate
                  ): Either[String, AppState] =
    BusyEditor.editDate(this, busyName, date)

  def editBusyDescription(
                           busyName: String,
                           description: String
                         ): Either[String, AppState] =
    BusyEditor.editDescription(this, busyName, description)

  def buildPlan(period: DateInterval): Either[String, AppState] =
    PlanningService.buildPlan(this, period)

  def rebuildPlan: Either[String, AppState] =
    PlanningService.rebuildPlan(this)

  def updateTaskProgress(
                         taskName: String,
                         addedTime: FiniteDuration
                       ): Either[String, AppState] =
    ProgressService.updateTaskProgress(this, taskName, addedTime)
  def markDayUnavailable(day: LocalDate): AppState =
    PlanningService.markDayUnavailable(this, day)

  def addWarning(warning: String): AppState =
    copy(warnings = warnings :+ warning)
