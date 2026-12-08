package app.cli.handlers

import app.AppState
import app.cli.CliCommandResult
import dto.datetime.TimeUtils

object BusyCommandHandler:
  def handles(command: String): Boolean = command == "edit-busy"

  def handle(state: AppState, parts: List[String]): Either[String, CliCommandResult] =
    parts match
      case _ :: name :: "--desc" :: values if values.nonEmpty =>
        state.editBusyDescription(name, values.mkString(" "))
          .map(result(name, s"Busy description edited: $name", s"Busy interval changed: description, $name"))
      case _ :: name :: "--date" :: date :: Nil =>
        for
          parsed <- TimeUtils.parseDate(date)
          updated <- state.editBusyDate(name, parsed)
        yield CliCommandResult(
          updated,
          Some(s"Busy date edited: $name"),
          Some(s"Busy interval changed: date, $name"),
          updated.warnings.size > state.warnings.size
        )
      case _ :: name :: "--start" :: start :: "--end" :: end :: rest =>
        for
          allowed <- overnight(rest)
          parsedStart <- TimeUtils.parseTime(start)
          parsedEnd <- TimeUtils.parseTime(end)
          updated <- state.editBusyTime(name, parsedStart, parsedEnd, allowed)
        yield result(name, s"Busy interval edited: $name", s"Busy interval changed: time, $name")(updated)
      case _ => Left("Usage: edit-busy NAME --start TIME --end TIME")

  private def overnight(rest: List[String]): Either[String, Boolean] =
    rest match
      case Nil => Right(false)
      case "--overnight" :: "on" :: Nil => Right(true)
      case "--overnight" :: "off" :: Nil => Right(false)
      case _ => Left("Value for --overnight must be on or off")

  private def result(name: String, message: String, log: String)(state: AppState) =
    CliCommandResult(state, Some(message), Some(log))
