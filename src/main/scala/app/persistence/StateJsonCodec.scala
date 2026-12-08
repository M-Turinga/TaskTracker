package app

import config.AppConfig
import dto.ISchedulableMission
import dto.datetime.TimeInterval
import scheduler.{DaysContainer, MissionInterval, ReserveInterval, ReserveKind, ScheduledDay}

import io.circe.Json

import java.time.{LocalDate, LocalDateTime, LocalTime}
import java.util.UUID
import scala.concurrent.duration.Duration
import scala.util.Try

object StateJsonCodec:
  private def planJson(plan: Option[DaysContainer]): Json =
    plan match
      case None => Json.Null
      case Some(value) =>
        Json.obj(
          "days" -> Json.fromValues(
            value.daysWithPlans.toSeq.map { case (date, day) =>
              Json.obj(
                "date" -> Json.fromString(date.toString),
                "isReserved" -> Json.fromBoolean(day.isReserved),
                "intervals" -> Json.fromValues(
                  day.intervals.map { interval =>
                    Json.obj(
                      "mission" -> MissionJsonCodec.missionJson(interval.mission),
             "start" -> Json.fromString(interval.time.startTime.toString),
                       "end" -> Json.fromString(interval.time.endTime.toString),
                       "allowCrossingMidnight" ->
                         Json.fromBoolean(interval.time.allowCrossingMidnight)
                    )
                  }
                ),
                "reserveIntervals" -> Json.fromValues(
                  day.reserveIntervals.map { reserve =>
                    Json.obj(
                      "start" -> Json.fromString(reserve.time.startTime.toString),
                      "end" -> Json.fromString(reserve.time.endTime.toString),
                      "kind" -> Json.fromString(reserve.kind.toString)
                    )
                  }
                )
              )
            }
          ),
          "reserveWarnings" -> Json.fromValues(
            value.reserveWarnings.map(Json.fromString)
          )
        )

  def encode(state: AppState): Json =
    Json.obj(
      "missions" -> Json.fromValues(
        state.missions.map(MissionJsonCodec.missionJson)
      ),
      "planningPeriod" -> (state.planningPeriod match
        case Some(period) => MissionJsonCodec.dateData(period)
        case None => Json.Null),
      "unavailableDays" -> Json.fromValues(
        state.unavailableDays.toSeq.map(day => Json.fromString(day.toString))
      ),
      "warnings" -> Json.fromValues(state.warnings.map(Json.fromString)),
      "plan" -> planJson(state.plan),
      "progressHistory" -> Json.fromValues(
        state.progressHistory.map { record =>
          Json.obj(
            "taskId" -> Json.fromString(record.taskId.toString),
            "taskName" -> Json.fromString(record.taskName),
            "addedMinutes" -> Json.fromLong(record.addedTime.toMinutes),
            "createdAt" -> Json.fromString(record.createdAt.toString),
            "date" -> Json.fromString(record.date.toString),
            "startTime" -> Json.fromString(record.startTime.toString),
            "endTime" -> Json.fromString(record.endTime.toString),
            "completedMinutes" -> Json.fromLong(record.completedMinutes)
          )
        }
      )
    )
  private def readPlan(value: Json): Either[String, DaysContainer] =
    for
      daysJson <- value.hcursor.downField("days").as[List[Json]]
        .left.map(_ => "Invalid plan days")
      reserveWarnings <- value.hcursor.downField("reserveWarnings")
        .as[Option[List[String]]]
        .left.map(_ => "Invalid plan warnings")
        .map(_.getOrElse(List.empty))
      days <- daysJson.foldLeft(
        Right(Map.empty[java.time.LocalDate, ScheduledDay]): Either[
          String,
          Map[java.time.LocalDate, ScheduledDay]
        ]
      ) { (result, dayJson) =>
        for
          values <- result
          cursor = dayJson.hcursor
          dateText <- cursor.get[String]("date")
            .left.map(_ => "Invalid plan date")
          date <- Try(LocalDate.parse(dateText))
            .toEither.left.map(_ => "Invalid plan date")
          isReserved <- cursor.get[Boolean]("isReserved")
            .left.map(_ => "Invalid plan reserved flag")
          intervalsJson <- cursor.downField("intervals").as[List[Json]]
            .left.map(_ => "Invalid plan intervals")
          intervals <- intervalsJson.foldLeft(
            Right(Seq.empty[MissionInterval]): Either[String, Seq[MissionInterval]]
          ) { (intervalResult, intervalJson) =>
            for
              intervalsValue <- intervalResult
              intervalCursor = intervalJson.hcursor
              missionJson <- intervalCursor.downField("mission").focus
                .toRight("Invalid plan mission")
              mission <- MissionJsonCodec.readMission(missionJson.hcursor)
               start <- intervalCursor.get[String]("start")
                 .left.map(_ => "Invalid plan interval start")
               end <- intervalCursor.get[String]("end")
                 .left.map(_ => "Invalid plan interval end")
               allowCrossingMidnight <- intervalCursor.getOrElse[Boolean](
                 "allowCrossingMidnight"
               )(false).left.map(_ => "Invalid plan overnight flag")
               time <- Try(TimeInterval(
                 LocalTime.parse(start),
                 LocalTime.parse(end),
                 allowCrossingMidnight
               ))
                .toEither.left.map(_ => "Invalid plan interval")
            yield intervalsValue :+ MissionInterval(mission, time)
          }
          reservesJson <- cursor.downField("reserveIntervals")
            .as[Option[List[Json]]]
            .left.map(_ => "Invalid plan reserves")
          reserves <- reservesJson.getOrElse(List.empty).foldLeft(
            Right(Seq.empty[ReserveInterval]): Either[
              String,
              Seq[ReserveInterval]
            ]
          ) { (reserveResult, reserveJson) =>
            for
              reserveValue <- reserveResult
              reserveCursor = reserveJson.hcursor
              start <- reserveCursor.get[String]("start")
                .left.map(_ => "Invalid reserve start")
              end <- reserveCursor.get[String]("end")
                .left.map(_ => "Invalid reserve end")
              kindText <- reserveCursor.get[String]("kind")
                .left.map(_ => "Invalid reserve kind")
              time <- Try(TimeInterval(LocalTime.parse(start), LocalTime.parse(end)))
                .toEither.left.map(_ => "Invalid reserve interval")
              kind <- Try(ReserveKind.valueOf(kindText))
                .toEither.left.map(_ => "Invalid reserve kind")
            yield reserveValue :+ ReserveInterval(time, kind)
          }
        yield values + (
          date -> ScheduledDay(date, isReserved, intervals, reserves)
        )
      }
    yield DaysContainer(days, reserveWarnings)


  def decode(json: Json, config: AppConfig): Either[String, AppState] =
    val cursor = json.hcursor
            for
              missionsJson <- cursor.downField("missions").as[List[Json]]
                .left.map(_ => "Invalid missions list")
              missions <- missionsJson.foldLeft(
                Right(Seq.empty): Either[String, Seq[ISchedulableMission]]
              ) { (result, missionJson) =>
                for
                  values <- result
                  mission <- MissionJsonCodec.readMission(missionJson.hcursor)
                yield values :+ mission
              }
              period <- cursor.downField("planningPeriod").focus match
                case None | Some(Json.Null) => Right(None)
                case Some(value) => MissionJsonCodec.readDate(value.hcursor).map(Some(_))
              unavailable <- cursor.downField("unavailableDays").as[List[String]]
                .flatMap(values => Try(values.map(LocalDate.parse).toSet)
                  .toEither.left.map(_ => "Invalid unavailable days"))
                .left.map(_ => "Invalid unavailable days")
              warnings <- cursor.downField("warnings").focus match
                case None | Some(Json.Null) => Right(Seq.empty)
                case Some(value) =>
                  value.as[List[String]]
                    .left.map(_ => "Invalid warnings")
                    .map(_.toSeq)
              savedPlan <- cursor.downField("plan").focus match
                case None | Some(Json.Null) => Right(None)
                case Some(value) => readPlan(value).map(Some(_))
              history <- cursor.downField("progressHistory").focus match
                case None | Some(Json.Null) => Right(Seq.empty)
                case Some(value) =>
                  value.as[List[Json]]
                    .left.map(_ => "Invalid progress history")
                    .flatMap { values =>
                      values.foldLeft(
                        Right(Seq.empty): Either[String, Seq[ProgressRecord]]
                      ) { (result, item) =>
                        for
                          records <- result
                          itemCursor = item.hcursor
                          taskId <- itemCursor.get[String]("taskId")
                            .left.map(_ => "Invalid progress task id")
                          taskName <- itemCursor.get[String]("taskName")
                            .left.map(_ => "Invalid progress task name")
                          minutes <- itemCursor.get[Long]("addedMinutes")
                            .left.map(_ => "Invalid progress duration")
                          createdAt <- itemCursor.get[String]("createdAt")
                            .left.map(_ => "Invalid progress date")
                          date <- itemCursor.getOrElse[String]("date")(
                            LocalDate.MIN.toString
                          ).left.map(_ => "Invalid progress block date")
                          startTime <- itemCursor.getOrElse[String]("startTime")(
                            LocalTime.MIN.toString
                          ).left.map(_ => "Invalid progress block start")
                          endTime <- itemCursor.getOrElse[String]("endTime")(
                            LocalTime.MIN.toString
                          ).left.map(_ => "Invalid progress block end")
                          completedMinutes <- itemCursor.getOrElse[Long](
                            "completedMinutes"
                          )(minutes).left.map(_ => "Invalid completed minutes")
                          record <- Try(ProgressRecord(
                            UUID.fromString(taskId),
                            taskName,
                            Duration(minutes, scala.concurrent.duration.MINUTES),
                            LocalDateTime.parse(createdAt),
                            LocalDate.parse(date),
                            LocalTime.parse(startTime),
                            LocalTime.parse(endTime),
                            completedMinutes
                          )).toEither.left.map(_ => "Invalid progress record")
                        yield records :+ record
                      }
                    }
              state = AppState(
                config,
                missions,
                period,
                savedPlan,
                unavailable,
                warnings,
                history
              )
            yield state


