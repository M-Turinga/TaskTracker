package dto.datetime

import java.time.format.DateTimeParseException
import scala.concurrent.duration.{FiniteDuration, NANOSECONDS}
import java.time.{DayOfWeek, LocalDate, LocalTime}
import scala.util.Try

object TimeUtils:
  private def required(
                        params: Map[String, String],
                        key: String
                      ): Either[String, String] =
    params.get(key).toRight(s"Missing required parameter: $key")

  def parseTime(value: String): Either[String, LocalTime] =
    Try(LocalTime.parse(value))
      .toEither
      .left
      .map(_ => s"Invalid time: $value")

  /**
   * Принимает FiniteDuration в минутах или часах
   * @param value строковое представлене
   * @return FiniteDuration
   */
  def parseDuration(value: String
                           ): Either[String, FiniteDuration] =

    val (amount, multiplier) =
      if value.endsWith("m") then (value.dropRight(1), 1)
      else if value.endsWith("h") then (value.dropRight(1), 60)
      else ("", 0)

    val validNumber =
      amount.nonEmpty &&
        amount.forall(c => c.isDigit || c == '.') &&
        amount.count(_ == '.') <= 1 &&
        !amount.startsWith(".") &&
        !amount.endsWith(".")

    if !validNumber then
      Left(s"Invalid duration: $value")
    else
      val minutes = BigDecimal(amount) * multiplier
      if minutes <= 0 then
        Left("Duration must be positive")
      else
        Right(
          FiniteDuration(
            (minutes * BigDecimal(60_000_000_000L)).toLong,
            NANOSECONDS
          )
        )

  /**
   * Из строки в LocalDate
   * @param value
   * @return
   */
  def parseDate(value: String): Either[String, LocalDate] =
    try
      Right(LocalDate.parse(value))
    catch
      case _: DateTimeParseException =>
        Left(s"Invalid date: $value")

  def parseWeekdays(value: String): Either[String, Set[DayOfWeek]] =
    val days = Map(
      "ПН" -> DayOfWeek.MONDAY,
      "ВТ" -> DayOfWeek.TUESDAY,
      "СР" -> DayOfWeek.WEDNESDAY,
      "ЧТ" -> DayOfWeek.THURSDAY,
      "ПТ" -> DayOfWeek.FRIDAY,
      "СБ" -> DayOfWeek.SATURDAY,
      "ВС" -> DayOfWeek.SUNDAY
    )

    val tokens = value.trim.split("\\s+").toList

    val unknown = tokens.filterNot(days.contains)

    if tokens.isEmpty || tokens.exists(_.isEmpty) then
      Left("Weekdays cannot be empty")
    else if unknown.nonEmpty then
      Left(s"Invalid weekdays: ${unknown.mkString(", ")}")
    else
      Right(tokens.map(days).toSet)
  

  def parseMissionTime(
                        map: Map[String, String]
                      ): Either[String, MissionTime] =
    val hasDuration = map.contains("--dur")
    val hasStart = map.contains("-st")
    val hasEnd = map.contains("-et")

    if hasDuration then
      if hasStart || hasEnd then
        Left("Use either --dur or -st/-et")
      else
        for
          durationStr <- required(map, "--dur")
          duration <- parseDuration(durationStr)
        yield MissionTime.Duration(duration)

    else if hasStart && hasEnd then
      for
        startStr <- required(map, "-st")
        start <- parseTime(startStr)
        endStr <- required(map, "-et")
        end <- parseTime(endStr)
        allowCrossingMidnight <- map.get("--overnight") match
          case None => Right(false)
          case Some("on") => Right(true)
          case Some("off") => Right(false)
          case Some(value) => Left(s"Invalid value for --overnight: $value")

        validEnd <-
          if end.isAfter(start) ||
            (end.isBefore(start) && allowCrossingMidnight)
          then
            Right(end)
          else
            Left("End time must be later than start time")

      yield MissionTime.FixedInterval(
        dto.datetime.TimeInterval(start, end, allowCrossingMidnight)
      )

    else
      Left("Specify either --dur or both -st and -et")
 
