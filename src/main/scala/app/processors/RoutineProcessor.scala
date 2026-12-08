package app.processors

import parsing.ParsingUtils.getEitherWrapped
import dto.routine.Routine
import dto.datetime.{DateInterval, MissionTime}
import dto.datetime.TimeUtils.{parseDate, parseDuration, parseMissionTime, parseTime, parseWeekdays}
import dto.{DivideAbilities, SimpleMission}

import java.time.{DayOfWeek, LocalDate}
import java.util.UUID

class RoutineProcessor extends MissionProcessor:
  override val possibleFlags: Set[String] = Set(
    "-n", "--dur", "-st",
    "-et", "--desc", "--block",
    "--dis", "--sd", "--ed",
    "--weekdays", "--from", "--to", "--overnight", "--mandatory"
  )

  /**
   * Чтобы собрать рутину, обязательны параметры:
   * <ul>
     * <li> -n + имя - указать флаг и далее строку любую
     * <li> --dur длительность в часах вида "5m"/"2h"/"0.5h". Для этого варианта обязательно указать --block
   *
   * ИЛИ
     * <li> -st + время - начало интервала в формате "HH:mm"
     * <li> -et + время - конец интервала в формате "HH:mm"
   * </ul>
   * Не обязательны или не нужны:
   * <ul>
     * <li> Id - задастся автоматически
     * <li> --desc + описание регулярной задачи
     * <li> --block - минимальный блок для деления задачи. По умолчанию, задача неделима.
     * Если указано время, то указывается в формате как у --dur.
     * Также, если указано, задача автоматически становится доступной для деления
     * планировщиком на части.
     * <li> -p приоритет, выставляется автоматически mandatory
     * <li> --dis + on/off - временное отключение
     * <li> -sd + дата - задать дату начала выполнения регулярной задачи в формате "yyyy.MM.dd"
     * <li> -ed + дата - задать дату конца выполнения регулярной задачи в формате "yyyy.MM.dd"
     * <li> --weekdays + дни недели - задать дни недели, в которые будет выполняться регулярная задача. А
     * По умолчанию задача считается ежедневной. Формат: ПН ВТ СР ЧТ ПТ СБ ВС
   * </ul>
   */
  override def construct(map: Map[String, String]
                        ): Either[String, Routine] =
    for
      name <- getEitherWrapped(map, "-n")

      missionTime <- parseMissionTime(map)
      validMissionTime <- missionTime match
        case MissionTime.Duration(value) if value.toMinutes > 24 * 60 =>
          Left("Routine duration cannot be longer than one day")
        case _ =>
          Right(missionTime)

      _ <- map.get("--overnight") match
        case None | Some("on") | Some("off") => Right(())
        case Some(value) => Left(s"Invalid value for --overnight: $value")

      mandatory <- map.get("--mandatory") match
        case None => Right(true)
        case Some("on") => Right(true)
        case Some("off") => Right(false)
        case Some(value) => Left(s"Invalid value for --mandatory: $value")

      startDate <- map.get("--sd") match
        case Some(value) => parseDate(value)
        case None => Right(LocalDate.MIN)

      endDate <- map.get("--ed") match
        case Some(value) => parseDate(value)
        case None => Right(LocalDate.MAX)
      validEndDate <-
      if endDate.isBefore(startDate) then
        Left("Дата окончания не может быть раньше даты начала")
      else
        Right(endDate)

      daysOfWeek <- map.get("--weekdays") match
        case Some(value) => parseWeekdays(value)
        case None => Right(DayOfWeek.values().toSet)

      disabled <- map.get("--dis") match
        case Some("on") => Right(true)
        case Some("off") => Right(false)
        case Some(value) =>
          Left(s"Invalid value for --dis: $value")
        case None => Right(false)

      duration <- map.get("--dur") match
        case Some(value) => parseDuration(value)
        case None => Right(scala.concurrent.duration.Duration.Zero)

      block <- map.get("--block") match
        case Some(value) => parseDuration(value)
        case None => Right(scala.concurrent.duration.Duration.Zero)

      validBlock <-
        if map.contains("--block") && block > duration then
          Left("Minimum block cannot be greater than routine duration")
        else
          Right(block)

      allowedWindow <- (map.get("--from"), map.get("--to")) match
        case (None, None) =>
          Right(None)
        case (Some(from), Some(to)) =>
          for
            start <- parseTime(from)
            end <- parseTime(to)
            allowCrossingMidnight = map.get("--overnight").contains("on")
            result <-
              if start == end then
                Left("Allowed routine window cannot have zero duration")
              else if end.isBefore(start) && !allowCrossingMidnight then
                Left("Allowed routine window cannot cross midnight without --overnight on")
              else
                Right(Some(dto.datetime.TimeInterval(
                  start,
                  end,
                  allowCrossingMidnight
                )))
          yield result
        case _ =>
          Left("Both --from and --to are required for allowed window")
    yield
      val description = map.getOrElse("--desc", "")
      val mission = SimpleMission(
        UUID.randomUUID(),
        name,
        description
      )

         new Routine(
           mission,
        disabled,
         validMissionTime,
         DateInterval(startDate, validEndDate),
         daysOfWeek,
          DivideAbilities(map.contains("--block"), validBlock),
          mandatory,
          allowedWindow
       )

