package config

import io.circe.{Decoder, HCursor, Json}
import io.circe.parser.parse

import java.time.{DayOfWeek, LocalTime}
import java.util.Locale
import scala.io.Source
import scala.util.Using

case class DefaultRoutineConfig(
                                name: String,
                                description: String,
                                start: Option[LocalTime],
                                 end: Option[LocalTime],
                                 durationMinutes: Option[Long],
                                 minBlockMinutes: Long,
                                 daysOfWeek: Set[DayOfWeek],
                                 allowCrossingMidnight: Boolean = false
                               )

/**
 * Общая конфигурация приложения.
 *
 * В JSON время хранится строкой, например "07:00"
 * Так проще читать файл глазами и проще исправлять его вручную
 */
case class AppConfig(
                      planning: OneDayConfig,
                      defaultPlanningMode: String,
                      logFile: String,
                      stateFile: String,
                      reportDirectory: String,
                      priorities: Map[String, Int],
                      defaultRoutines: List[DefaultRoutineConfig] = List.empty
                    )

object AppConfig:

  private def readString(cursor: HCursor, name: String): Either[String, String] =
    cursor.get[String](name).left.map(error => s"Invalid string field '$name': ${error.getMessage}")

  private def readInt(cursor: HCursor, name: String): Either[String, Int] =
    cursor.get[Int](name).left.map(error => s"Invalid integer field '$name': ${error.getMessage}")

  private def readTime(cursor: HCursor, name: String): Either[String, LocalTime] =
    readString(cursor, name).flatMap { value =>
      try
        Right(LocalTime.parse(value))
      catch
        case _: Exception => Left(s"Invalid time field '$name': $value")
    }

  private def readDays(
                       cursor: HCursor,
                       routineName: String
                     ): Either[String, Set[DayOfWeek]] =
    cursor.get[List[Json]]("days")
      .left.map(_ => s"Invalid days for routine: $routineName")
      .flatMap { values =>
        values.foldLeft(
          Right(Set.empty): Either[String, Set[DayOfWeek]]
        ) { (result, value) =>
          result.flatMap { days =>
            val parsed = value.as[Int].toOption
              .flatMap(number =>
                scala.util.Try(DayOfWeek.of(number)).toOption
              )
              .orElse {
                value.as[String].toOption.flatMap { text =>
                  scala.util.Try(
                    DayOfWeek.valueOf(
                      text.trim.toUpperCase(Locale.ROOT)
                    )
                  ).toOption
                }
              }

            parsed match
              case Some(day) => Right(days + day)
              case None => Left(s"Invalid days for routine: $routineName")
          }
        }
      }

  private def readPlanning(cursor: HCursor): Either[String, OneDayConfig] =
    for
      dayStart <- readTime(cursor, "dayStart")
      dayEnd <- readTime(cursor, "dayEnd")
      maximumTaskHoursPerDay <- readInt(cursor, "maximumTaskHoursPerDay")
      minimumTaskBlockMinutes <- readInt(cursor, "minimumTaskBlockMinutes")
      maximumTaskBlockMinutes <- readInt(cursor, "maximumTaskBlockMinutes")
      breakAfterMinutes <- readInt(cursor, "breakAfterMinutes")
      breakDurationMinutes <- readInt(cursor, "breakDurationMinutes")
      dailyReserveMinutes <- readInt(cursor, "dailyReserveMinutes")
      deadlineReserveDays <- readInt(cursor, "deadlineReserveDays")
      periodReserveMinutes <- cursor.getOrElse[Int]("periodReserveMinutes")(0)
        .left.map(error => s"Invalid integer field 'periodReserveMinutes': ${error.getMessage}")
      result = OneDayConfig(
        dayStart,
        dayEnd,
        maximumTaskHoursPerDay,
        minimumTaskBlockMinutes,
        maximumTaskBlockMinutes,
        breakAfterMinutes,
        breakDurationMinutes,
        dailyReserveMinutes,
        deadlineReserveDays,
        periodReserveMinutes
      )
      _ <- OneDayConfig.validateConfig(result)
    yield result

  private def readDefaultRoutines(
                                  cursor: HCursor
                                ): Either[String, List[DefaultRoutineConfig]] =
    cursor.downField("defaultRoutines").focus match
      case None =>
        Right(List.empty)
      case Some(value) =>
        value.as[List[io.circe.Json]]
          .left.map(_ => "Invalid defaultRoutines")
          .flatMap { values =>
            values.foldLeft(
              Right(List.empty): Either[String, List[DefaultRoutineConfig]]
            ) { (result, json) =>
              for
                routines <- result
                routineCursor = json.hcursor
                name <- readString(routineCursor, "name")
                description <- routineCursor.get[Option[String]]("description")
                  .left.map(_ => s"Invalid description for routine: $name")
                  .map(_.getOrElse(""))
                parsedDays <- readDays(routineCursor, name)
                startText <- routineCursor.get[Option[String]]("start")
                  .left.map(_ => s"Invalid start for routine: $name")
                endText <- routineCursor.get[Option[String]]("end")
                  .left.map(_ => s"Invalid end for routine: $name")
                start <- startText match
                  case None => Right(None)
                  case Some(text) =>
                    scala.util.Try(LocalTime.parse(text)).toEither
                      .left.map(_ => s"Invalid start for routine: $name")
                      .map(Some(_))
                end <- endText match
                  case None => Right(None)
                  case Some(text) =>
                    scala.util.Try(LocalTime.parse(text)).toEither
                      .left.map(_ => s"Invalid end for routine: $name")
                      .map(Some(_))
                duration <- routineCursor.get[Option[Long]]("durationMinutes")
                  .left.map(_ => s"Invalid duration for routine: $name")
                minBlock <- routineCursor.getOrElse[Long]("minBlockMinutes")(0L)
                  .left.map(_ => s"Invalid block for routine: $name")
                allowCrossingMidnight <- routineCursor
                  .getOrElse[Boolean]("allowCrossingMidnight")(false)
                  .left.map(_ => s"Invalid overnight flag for routine: $name")
                 _ <-
                   if minBlock < 0 then
                     Left(s"Negative minBlockMinutes for routine: $name")
                   else if duration.exists(_ <= 0) then
                     Left(s"durationMinutes must be positive for routine: $name")
                   else if duration.exists(_ > 24 * 60) then
                     Left(s"Routine duration cannot exceed one day: $name")
                   else if start.isDefined != end.isDefined then
                     Left(s"Both start and end are required for routine: $name")
                   else if (start, end) match
                      case (Some(startTime), Some(endTime)) => startTime == endTime
                      case _ => false
                   then
                     Left(s"Routine start and end cannot be equal: $name")
                   else if start.isDefined && duration.isDefined then
                     Left(s"Routine cannot specify both time and duration: $name")
                   else if start.isEmpty && duration.isEmpty then
                     Left(s"Routine must have time or duration: $name")
                   else if duration.exists(value => minBlock > value) then
                      Left(s"minBlockMinutes cannot exceed duration for routine: $name")
                   else if (start, end) match
                      case (Some(startTime), Some(endTime)) =>
                        endTime.isBefore(startTime) && !allowCrossingMidnight
                      case _ => false
                    then
                      Left(s"Routine cannot cross midnight without permission: $name")
                   else
                     Right(())
               yield routines :+ DefaultRoutineConfig(
                name,
                description,
                start,
                end,
                duration,
                minBlock,
                 parsedDays,
                 allowCrossingMidnight
               )
            }
          }

  private def readConfig(cursor: HCursor): Either[String, AppConfig] =
    for
      planningCursor <- cursor.downField("planning").success
        .toRight("Missing object field: planning")
      planning <- readPlanning(planningCursor)
      defaultPlanningMode <- readString(cursor, "defaultPlanningMode")
      logFile <- readString(cursor, "logFile")
      stateFile <- readString(cursor, "stateFile")
      reportDirectory <- readString(cursor, "reportDirectory")
      priorities <- cursor.get[Map[String, Int]]("priorities")
        .left.map(error => s"Invalid priorities: ${error.getMessage}")
      defaultRoutines <- readDefaultRoutines(cursor)
      result = AppConfig(
        planning,
        defaultPlanningMode,
        logFile,
        stateFile,
        reportDirectory,
        priorities,
        defaultRoutines
      )
      _ <- validate(result)
    yield result

  private def validate(config: AppConfig): Either[String, Unit] =
    val validMode =
      config.defaultPlanningMode == "early" ||
        config.defaultPlanningMode == "balanced"
    val validPaths =
      config.logFile.nonEmpty &&
        config.stateFile.nonEmpty &&
        config.reportDirectory.nonEmpty
    val validPriorities =
      config.priorities.nonEmpty &&
        config.priorities.values.forall(_ >= 0)

    if !validMode then
      Left(s"Unknown planning mode: ${config.defaultPlanningMode}")
    else if !validPaths then
      Left("Configuration paths cannot be empty")
    else if !validPriorities then
      Left("Priority values cannot be negative")
    else
      Right(())

  private def parseText(text: String): Either[String, AppConfig] =
    parse(text)
      .left
      .map(error => s"Invalid JSON: ${error.getMessage}")
      .flatMap(json => readConfig(json.hcursor))

  def loadJson: String => Either[String, AppConfig] =
    path =>
      try
        val text = java.nio.file.Files.readString(java.nio.file.Path.of(path))
        parseText(text)
      catch
        case error: Exception =>
          Left(s"Cannot read configuration: ${error.getMessage}")

  def loadResource(resourceName: String): Either[String, AppConfig] =
    Option(getClass.getResourceAsStream(s"/$resourceName")) match
      case None =>
        Left(s"Configuration resource not found: $resourceName")
      case Some(stream) =>
        Using.resource(Source.fromInputStream(stream, "UTF-8")) { source =>
          parseText(source.mkString)
        }

  def loadDefault: Either[String, AppConfig] =
    val externalPath = java.nio.file.Path.of("planner-config.json")
    if java.nio.file.Files.exists(externalPath) then
      loadJson(externalPath.toString)
    else
      loadResource("planner-config.json")
