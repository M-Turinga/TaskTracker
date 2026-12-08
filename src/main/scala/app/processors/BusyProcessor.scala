package app.processors

import parsing.ParsingUtils.getEitherWrapped
import dto.busy.Busy
import dto.datetime.TimeUtils.{parseDate, parseTime}
import dto.datetime.{DateInterval, TimeInterval}
import dto.{SimpleMission}

import java.util.UUID

class BusyProcessor extends MissionProcessor:
  override val possibleFlags: Set[String] =
    Set("-n", "-d", "-s", "-e", "--desc", "--overnight")
    
  /**
   * Чтобы собрать busy, обязательны параметры:
   * <ul>
   * <li> -n + имя - имя разового занятого интервала
   * <li> -d + дата - день, на который задаётся занятый интервал,
   * в формате "yyyy-MM-dd"
   * <li> -s + время - начало интервала в формате "HH:mm"
   * <li> -e + время - конец интервала в формате "HH:mm"
   * </ul>
   * Не обязательны:
   * <ul>
   * <li> Id - задаётся автоматически
   * <li> --desc + описание разового занятого интервала.
   * По умолчанию пустое
   * <li> Приоритет - автоматически устанавливается в fixed_time
   * </ul>
   */
  override def construct(
                          parameters: Map[String, String]
                       ): Either[String, Busy] =
    for
      name <- getEitherWrapped(parameters, "-n")

      dateStr <- getEitherWrapped(parameters, "-d")
      date <- parseDate(dateStr)

      startStr <- getEitherWrapped(parameters, "-s")
      start <- parseTime(startStr)

       endStr <- getEitherWrapped(parameters, "-e")
       end <- parseTime(endStr)

       allowCrossingMidnight <- parameters.get("--overnight") match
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
            Left("Время окончания должно быть позже времени начала") //заменить на функцию
    yield
      val description = parameters.getOrElse("--desc", "")
      val mission = SimpleMission(UUID.randomUUID(), name, description)
        Busy(
         mission,
         DateInterval(date),
         TimeInterval(start, validEnd, allowCrossingMidnight)
       )

