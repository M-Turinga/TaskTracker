package app

import dto.{DivideAbilities, ISchedulableMission, MissionPriority, SimpleMission}
import dto.busy.Busy
import dto.datetime.{DateInterval, MissionTime, TimeInterval}
import dto.routine.Routine
import dto.task.{Task, TaskState}

import io.circe.Json

import java.time.{DayOfWeek, LocalDate, LocalDateTime, LocalTime}
import java.util.UUID
import scala.concurrent.duration.Duration
import scala.util.Try

object MissionJsonCodec:
  private def missionData(mission: SimpleMission): Json =
    Json.obj(
      "id" -> Json.fromString(mission.id.toString),
      "name" -> Json.fromString(mission.name),
      "description" -> Json.fromString(mission.description),
      "createdAt" -> Json.fromString(mission.createdAt.toString)
    )

  def dateData(date: DateInterval): Json =
    Json.obj(
      "start" -> Json.fromString(date.startDate.toString),
      "end" -> Json.fromString(date.endDate.toString)
    )

  def durationMinutes(value: scala.concurrent.duration.FiniteDuration): Json =
    Json.fromLong(value.toMinutes)

  def missionJson(mission: ISchedulableMission): Json =
    mission match
      case task: Task =>
        Json.obj(
          "type" -> Json.fromString("task"),
          "mission" -> missionData(task.task),
          "priority" -> Json.fromString(task.priority.value),
          "state" -> Json.fromString(task.taskState.toString),
          "date" -> dateData(task.date),
          "durationMinutes" -> durationMinutes(task.duration),
          "timeSpentMinutes" -> durationMinutes(task.timeSpent),
           "divisible" -> Json.fromBoolean(task.divideAbilities.divisible),
           "minBlockMinutes" -> durationMinutes(task.divideAbilities.minBlockHours),
           "useReserve" -> Json.fromBoolean(task.useReserve)
         )

      case routine: Routine =>
        val time = routine.time match
          case MissionTime.FixedInterval(interval) =>
            Json.obj(
              "kind" -> Json.fromString("fixed"),
             "start" -> Json.fromString(interval.startTime.toString),
             "end" -> Json.fromString(interval.endTime.toString),
             "allowCrossingMidnight" ->
               Json.fromBoolean(interval.allowCrossingMidnight)
            )
          case MissionTime.Duration(value) =>
            Json.obj(
              "kind" -> Json.fromString("duration"),
              "minutes" -> Json.fromLong(value.toMinutes)
            )

        Json.obj(
          "type" -> Json.fromString("routine"),
          "mission" -> missionData(routine.task),
          "disabled" -> Json.fromBoolean(routine.temporarilyDisabled),
          "mandatory" -> Json.fromBoolean(routine.mandatory),
          "time" -> time,
          "date" -> dateData(routine.date),
          "allowedWindow" -> (routine.allowedWindow match
            case Some(window) =>
              Json.obj(
               "start" -> Json.fromString(window.startTime.toString),
                "end" -> Json.fromString(window.endTime.toString),
                "allowCrossingMidnight" ->
                  Json.fromBoolean(window.allowCrossingMidnight)
              )
            case None => Json.Null),
          "weekdays" -> Json.fromValues(
            routine.daysOfWeek.toSeq.map(day => Json.fromInt(day.getValue))
          ),
          "divisible" -> Json.fromBoolean(routine.divideAbilities.divisible),
          "minBlockMinutes" -> durationMinutes(routine.divideAbilities.minBlockHours)
        )

      case busy: Busy =>
        Json.obj(
          "type" -> Json.fromString("busy"),
          "mission" -> missionData(busy.task),
          "date" -> dateData(busy.date),
           "start" -> Json.fromString(busy.concreteTime.startTime.toString),
           "end" -> Json.fromString(busy.concreteTime.endTime.toString),
           "allowCrossingMidnight" ->
             Json.fromBoolean(busy.concreteTime.allowCrossingMidnight)
         )
  private def readString(cursor: io.circe.ACursor, name: String): Either[String, String] =
    cursor.get[String](name).left.map(_ => s"Invalid field '$name'")

  private def readBoolean(cursor: io.circe.ACursor, name: String): Either[String, Boolean] =
    cursor.get[Boolean](name).left.map(_ => s"Invalid field '$name'")

  private def readLong(cursor: io.circe.ACursor, name: String): Either[String, Long] =
    cursor.get[Long](name).left.map(_ => s"Invalid field '$name'")

  def readMissionData(cursor: io.circe.ACursor): Either[String, SimpleMission] =
    for
      id <- readString(cursor, "id")
      name <- readString(cursor, "name")
      description <- readString(cursor, "description")
      createdAt <- readString(cursor, "createdAt")
      result <- Try(SimpleMission(
        UUID.fromString(id),
        name,
        description,
        LocalDateTime.parse(createdAt)
      )).toEither.left.map(_ => "Invalid mission data")
    yield result

  def readDate(cursor: io.circe.ACursor): Either[String, DateInterval] =
    for
      start <- readString(cursor, "start")
      end <- readString(cursor, "end")
      result <- Try(DateInterval(LocalDate.parse(start), LocalDate.parse(end)))
        .toEither.left.map(_ => "Invalid date interval")
    yield result

  def readDurationMinutes(
                                  cursor: io.circe.ACursor,
                                  name: String
                                ): Either[String, scala.concurrent.duration.FiniteDuration] =
    readLong(cursor, name).flatMap { value =>
      if value < 0 then Left(s"Duration cannot be negative: $name")
      else Right(Duration(value, scala.concurrent.duration.MINUTES))
    }

  def readMission(cursor: io.circe.HCursor): Either[String, ISchedulableMission] =
    for
      missionType <- readString(cursor, "type")
      mission <- readMissionData(cursor.downField("mission"))
      result <- missionType match
        case "task" =>
          for
            priorityValue <- readString(cursor, "priority")
            priority <- MissionPriority.parsePriority(priorityValue)
            stateValue <- readString(cursor, "state")
            taskState <- Try(TaskState.valueOf(stateValue))
              .toEither.left.map(_ => s"Invalid task state: $stateValue")
            date <- readDate(cursor.downField("date"))
            duration <- readDurationMinutes(cursor, "durationMinutes")
            timeSpent <- readDurationMinutes(cursor, "timeSpentMinutes")
             divisible <- readBoolean(cursor, "divisible")
             minBlock <- readDurationMinutes(cursor, "minBlockMinutes")
             useReserve <- cursor.getOrElse[Boolean]("useReserve")(false)
               .left.map(error => s"Invalid field 'useReserve': ${error.getMessage}")
          yield Task(
            mission,
            priority,
            taskState,
            date,
            duration,
            timeSpent,
             DivideAbilities(divisible, minBlock),
             useReserve = useReserve
          )

        case "busy" =>
          for
            date <- readDate(cursor.downField("date"))
             start <- readString(cursor, "start")
             end <- readString(cursor, "end")
             allowCrossingMidnight <- cursor.getOrElse[Boolean](
               "allowCrossingMidnight"
             )(false).left.map(_ => "Invalid overnight flag")
             interval <- Try(TimeInterval(
               LocalTime.parse(start),
               LocalTime.parse(end),
               allowCrossingMidnight
             ))
              .toEither.left.map(_ => "Invalid busy interval")
          yield Busy(mission, date, interval)

        case "routine" =>
          for
            disabled <- readBoolean(cursor, "disabled")
            mandatory <- readBoolean(cursor, "mandatory")
            date <- readDate(cursor.downField("date"))
            weekdays <- cursor.downField("weekdays").as[List[Int]]
              .left.map(_ => "Invalid routine weekdays")
            timeKind <- readString(cursor.downField("time"), "kind")
            routineTime <- if timeKind == "fixed" then
              for
                start <- readString(cursor.downField("time"), "start")
                end <- readString(cursor.downField("time"), "end")
                allowCrossingMidnight <- cursor
                  .downField("time")
                  .getOrElse[Boolean]("allowCrossingMidnight")(false)
                  .left.map(_ => "Invalid routine overnight flag")
                interval <- Try(TimeInterval(LocalTime.parse(start), LocalTime.parse(end)))
                  .toEither.left.map(_ => "Invalid routine interval")
              yield MissionTime.FixedInterval(
                interval.copy(allowCrossingMidnight = allowCrossingMidnight)
              )
            else
              readDurationMinutes(cursor.downField("time"), "minutes").map(value =>
                MissionTime.Duration(value)
              )
            divisible <- readBoolean(cursor, "divisible")
            minBlock <- readDurationMinutes(cursor, "minBlockMinutes")
            days <- Try(weekdays.map(DayOfWeek.of).toSet)
              .toEither.left.map(_ => "Invalid weekday value")
            allowedWindow <- cursor.downField("allowedWindow").focus match
              case None | Some(Json.Null) => Right(None)
              case Some(value) =>
                for
                   start <- readString(value.hcursor, "start")
                   end <- readString(value.hcursor, "end")
                   allowCrossingMidnight <- value.hcursor
                     .getOrElse[Boolean]("allowCrossingMidnight")(false)
                     .left.map(_ => "Invalid routine window overnight flag")
                   interval <- Try(TimeInterval(
                     LocalTime.parse(start),
                     LocalTime.parse(end),
                     allowCrossingMidnight
                   )).toEither.left.map(_ => "Invalid routine window")
                yield Some(interval)
          yield Routine(
            mission,
            disabled,
            routineTime,
            date,
            days,
            DivideAbilities(divisible, minBlock),
            mandatory,
            allowedWindow
          )

        case _ =>
          Left(s"Unknown mission type: $missionType")
    yield result
