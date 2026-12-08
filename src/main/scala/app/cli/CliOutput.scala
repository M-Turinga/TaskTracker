package app.cli

import app.*
import dto.busy.Busy
import dto.routine.Routine
import dto.task.Task
import dto.ISchedulableMission
import presentation.DurationFormatter

import java.time.LocalDate

object CliOutput:
  def showMission(mission: dto.ISchedulableMission): Unit =
    mission match
      case task: Task =>
        println(s"Created task: ${task.task.name}")
        println(s"  Priority: ${task.priority.value}")
        println(s"  Duration: ${DurationFormatter.format(task.duration)}")
        println(s"  Period: ${task.date.startDate} - ${task.date.endDate}")
  
      case routine: Routine =>
        println(s"Created routine: ${routine.task.name}")
        println(s"  Active: ${!routine.temporarilyDisabled}")
        println(s"  Period: ${routine.date.startDate} - ${routine.date.endDate}")
  
      case busy: Busy =>
        println(s"Created busy interval: ${busy.task.name}")
        println(s"  Date: ${busy.date.startDate}")
        println(
          s"  Time: ${busy.concreteTime.startTime} - ${busy.concreteTime.endTime}"
        )
  
      case _ =>
        println("Created mission")
  
  
  def showDay(state: AppState, day: LocalDate): Unit =
    state.plan match
      case None =>
        println("Plan has not been built yet")
  
      case Some(plan) =>
        plan.daysWithPlans.get(day) match
          case None =>
            println(s"No plan for $day")
  
          case Some(scheduledDay) =>
             println(s"Plan for $day")
             println(
               ScheduleView.daySummary(
                 scheduledDay,
                 state.config.planning
               )
             )
  
              if scheduledDay.isReserved then
               println("  Day is unavailable")
             else if scheduledDay.intervals.isEmpty &&
               scheduledDay.reserveIntervals.isEmpty then
               println("  No scheduled intervals")
             else
               scheduledDay.reserveIntervals
                .map(interval =>
                    (
                      interval.time.startTime,
                      interval.time.endTime,
                      s"Rest and reserve (${interval.kind})"
                    )
                  )
                 .concat(
               scheduledDay.intervals
                 .map(item =>
                   (item.time.startTime, item.time.endTime, item.mission.name)
                 ))
                 .sortBy(_._1)
                 .foreach { case (start, end, name) =>
                   println(
                     s"  $start - $end  $name"
                   )
                 }
  
  def showWeek(state: AppState, day: LocalDate): Unit =
    val monday = day.minusDays(day.getDayOfWeek.getValue - 1)
    println(s"Week starting $monday")
    (0 until 7).foreach { offset =>
      val currentDay = monday.plusDays(offset)
      showDay(state, currentDay)
    }
  
  def showPeriod(state: AppState): Unit =
    println(ScheduleView.period(state))
  
  def showTaskSchedule(state: AppState, taskName: String): Unit =
    println(ScheduleView.task(state, taskName))
  
  def showTasks(state: AppState): Unit =
    if state.missions.isEmpty then
      println("No missions")
    else
      state.missions.foreach {
        case task: Task =>
          println(
            s"Task: ${task.task.name}, " +
              s"${DurationFormatter.format(task.remainingTime)} remaining, " +
              s"state: ${task.taskState}"
          )
        case routine: Routine =>
          println(
            s"Routine: ${routine.task.name}, " +
              s"disabled: ${routine.temporarilyDisabled}"
          )
        case busy: Busy =>
          println(
            s"Busy: ${busy.task.name}, " +
              s"${busy.date.startDate} " +
              s"${busy.concreteTime.startTime}-${busy.concreteTime.endTime}"
          )
        case _ =>
          println("Unknown mission")
      }
  
  def showUnplaced(state: AppState): Unit =
    val tasks = ReportGenerator.unavailableTasks(state)
    if tasks.isEmpty then
      println("No unplaced tasks")
    else
      tasks.foreach { case (name, missing) =>
        println(s"$name: $missing missing")
      }
  
  def showOverloaded(state: AppState): Unit =
    val days = ReportGenerator.overloadedDays(state)
    if days.isEmpty then
      println("No overloaded days")
    else
      AppLogger.log(
        state.config.logFile,
        s"OVERLOAD detected: ${days.mkString(", ")}"
      )
      days.foreach(day => println(day))
  
  def showHelp(): Unit =
    println("Available commands:")
    println("  task -n NAME -p PRIORITY -s DATE -e DATE --dur TIME [--block TIME]")
     println("  routine -n NAME --dur TIME --block TIME")
     println("  routine -n NAME -st TIME -et TIME [--overnight on]")
     println("       [--mandatory on|off]")
     println("  busy -n NAME -d DATE -s TIME -e TIME [--overnight on]")
    println("  defaults")
    println("  tasks")
    println("  unplaced")
     println("  overloaded")
     println("  delete NAME")
     println("  cancel TASK_NAME")
    println("  edit OLD_NAME --name NEW_NAME")
     println("  edit-task NAME --dur TIME")
     println("  edit-task NAME --desc TEXT")
     println("  edit-task NAME --start DATE")
     println("  edit-task NAME --block TIME --divisible on|off")
    println("  edit-task NAME --priority PRIORITY")
     println("  edit-task NAME --end DATE")
     println("  reserve TASK_NAME on|off")
     println("  edit-routine NAME --disabled on|off")
     println("  edit-routine NAME --desc TEXT")
     println("  edit-routine NAME --days MON,WED --start-date DATE --end-date DATE")
     println("  edit-busy NAME --desc TEXT")
      println("  edit-busy NAME --start TIME --end TIME [--overnight on] [--date DATE]")
    println("  plan START_DATE END_DATE")
     println("  day DATE")
     println("  week DATE")
     println("  period")
     println("  schedule TASK_NAME")
     println("  progress TASK_NAME HOURS")
    println("  unavailable DATE")
    println("  rebuild")
    println("  report")
    println("  reload")
    println("  save")
    println("  load")
     println("  exit")
  

