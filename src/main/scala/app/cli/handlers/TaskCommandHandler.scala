package app.cli.handlers

import app.AppState
import app.cli.CliCommandResult
import dto.MissionPriority
import dto.datetime.TimeUtils

object TaskCommandHandler:
  def handles(command: String): Boolean =
    Set("reserve", "edit-task", "cancel", "progress").contains(command)

  def handle(state: AppState, parts: List[String]): Either[String, CliCommandResult] =
    parts match
      case _ :: name :: "on" :: Nil if parts.head == "reserve" =>
        state.editTaskReserve(name, allowed = true).map(result(name, s"Reserve usage for '$name': on", s"Reserve permission changed: $name -> on"))
      case _ :: name :: "off" :: Nil if parts.head == "reserve" =>
        state.editTaskReserve(name, allowed = false).map(result(name, s"Reserve usage for '$name': off", s"Reserve permission changed: $name -> off"))
      case _ :: name :: "--desc" :: values if parts.head == "edit-task" && values.nonEmpty =>
        state.editTaskDescription(name, values.mkString(" ")).map(result(name, s"Task description edited: $name", s"Task changed: description, $name"))
      case _ :: name :: "--start" :: value :: Nil if parts.head == "edit-task" =>
        parseDate(value).flatMap(state.editTaskStartDate(name, _))
          .map(result(name, s"Task start date edited: $name", s"Task changed: start date, $name"))
      case _ :: name :: "--block" :: block :: "--divisible" :: value :: Nil if parts.head == "edit-task" =>
        for
          duration <- TimeUtils.parseDuration(block)
          divisible <- parseOnOff(value, "Divisible value")
          updated <- state.editTaskDivision(name, divisible, duration)
        yield result(name, s"Task division edited: $name", s"Task changed: block/divisibility, $name")(updated)
      case _ :: name :: "--dur" :: value :: Nil if parts.head == "edit-task" =>
        TimeUtils.parseDuration(value).flatMap(state.editTaskDuration(name, _))
          .map(result(name, s"Task edited: $name", s"Task duration edited: $name"))
      case _ :: name :: "--priority" :: value :: Nil if parts.head == "edit-task" =>
        MissionPriority.parsePriority(value).flatMap(state.editTaskPriority(name, _))
          .map(result(name, s"Task priority edited: $name", s"Task priority edited: $name"))
      case _ :: name :: "--end" :: value :: Nil if parts.head == "edit-task" =>
        parseDate(value).flatMap(state.editTaskEndDate(name, _))
          .map(result(name, s"Task deadline edited: $name", s"Task deadline edited: $name"))
      case _ :: name :: Nil if parts.head == "cancel" =>
        state.cancelTask(name).map(result(name, s"Task cancelled: $name", s"Task cancelled: $name"))
      case _ :: name :: value :: Nil if parts.head == "progress" =>
        val normalized = if value.endsWith("h") || value.endsWith("m") then value else s"${value}h"
        for
          duration <- TimeUtils.parseDuration(normalized)
          updated <- state.updateTaskProgress(name, duration)
        yield result(name, s"Progress updated for task: $name", s"Progress recorded for task: $name, duration: $duration")(updated)
      case _ if parts.head == "reserve" => Left("Usage: reserve TASK_NAME on|off")
      case _ if parts.head == "edit-task" => Left("Usage: edit-task NAME --dur TIME")
      case _ if parts.head == "cancel" => Left("Usage: cancel TASK_NAME")
      case _ => Left("Usage: progress TASK_NAME HOURS")

  private def result(name: String, message: String, log: String)(state: AppState): CliCommandResult =
    CliCommandResult(state, Some(message), Some(log))

  private def parseDate(value: String) = TimeUtils.parseDate(value)

  private def parseOnOff(value: String, label: String): Either[String, Boolean] =
    value match
      case "on" => Right(true)
      case "off" => Right(false)
      case _ => Left(s"$label must be on or off")
