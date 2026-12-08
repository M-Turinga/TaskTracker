package app.cli.handlers

import app.AppState
import dto.datetime.TimeUtils

object RoutineCommandHandler:
  final case class Success(
                           state: AppState,
                           message: String,
                           logMessage: String
                         )

  def edit(state: AppState, parts: List[String]): Either[String, Success] =
    parts match
      case _ :: name :: "--desc" :: values if values.nonEmpty =>
        state.editRoutineDescription(name, values.mkString(" "))
          .map(newState =>
            Success(
              newState,
              s"Routine description edited: $name",
              s"Routine changed: description, $name"
            )
          )

      case _ :: name :: "--days" :: daysText ::
          "--start-date" :: start :: "--end-date" :: end :: Nil =>
        for
          days <- TimeUtils.parseWeekdays(daysText.replace(",", " "))
          parsedStart <- TimeUtils.parseDate(start)
          parsedEnd <- TimeUtils.parseDate(end)
          afterDays <- state.editRoutineDays(name, days)
          newState <- afterDays.editRoutinePeriod(
            name,
            parsedStart,
            parsedEnd
          )
        yield Success(
          newState,
          s"Routine period and days edited: $name",
          s"Routine changed: days and period, $name"
        )

      case _ :: name :: "--disabled" :: "on" :: Nil =>
        state.editRoutineDisabled(name, true)
          .map(newState =>
            Success(
              newState,
              s"Routine disabled: $name",
              s"Routine changed: disabled on, $name"
            )
          )

      case _ :: name :: "--disabled" :: "off" :: Nil =>
        state.editRoutineDisabled(name, false)
          .map(newState =>
            Success(
              newState,
              s"Routine enabled: $name",
              s"Routine changed: disabled off, $name"
            )
          )

      case _ =>
        Left(
          "Usage: edit-routine NAME " +
            "--desc TEXT | --days ПН,СР --start-date DATE --end-date DATE | " +
            "--disabled on|off"
        )
