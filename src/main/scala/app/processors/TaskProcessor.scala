package app.processors

import parsing.ParsingUtils.getEitherWrapped
import dto.MissionPriority.parsePriority
import dto.datetime.DateInterval
import dto.datetime.TimeUtils.{parseDate, parseDuration}
import dto.task.{Task, TaskState}
import dto.{DivideAbilities,  SimpleMission}

import java.util.UUID
import scala.concurrent.duration.{Duration}

class TaskProcessor extends MissionProcessor:
  override val possibleFlags: Set[String] = Set(
    "-n", "-p", "-s",
    "-e", "--dur", "--desc", "--block"
  )

  /**
   * Чтобы собрать таску, обязательны параметры:
   * <ul>
   * <li> -n + имя - указать флаг и далее строку любую
   * <li> -p приоритет [low, normal, high, critical]
   * <li> -s начало - задать дату начала задачи
   * <li> --dur длительность в часах вида "5m"/"2h"/"0.5h".
   * Ничего, кроме часов и минут нельзя
   * </ul>
   * Не обязательны или не нужны:
   * <ul>
   * <li> Id - задастся автоматически
   * <li> --desc + описание задачи
   * <li> TaskState - автоматически Planned
   * <li> -e дедлайн - дата конца актуальности задачи
   * <li> timeSpent - время, уже потраченное на задачу. Автоматически 0
   * <li> --block - минимальный блок для деления задачи. По умолчанию, задача неделима.
   * Если указано время, то указывается в формате как у --dur.
   * Также, если указано, задача автоматически становится доступной для деления
   * планировщиком на части.
   * </ul>
   */
  override def construct(
                         map: Map[String, String]
                       ): Either[String, Task] =
    for
      name <- getEitherWrapped(map, "-n")
      
      priorityStr <- getEitherWrapped(map, "-p")
      priority <- parsePriority(priorityStr)
      
      startStr <- getEitherWrapped(map, "-s")
      start <- parseDate(startStr)
      endStr <- getEitherWrapped(map, "-e")
      end <- parseDate(endStr)
      validEnd <-
        if end.isBefore(start) then
          Left("Дедлайн не может быть раньше даты начала")
        else
          Right(end)
      
      durationStr <- getEitherWrapped(map, "--dur")
      duration <- parseDuration(durationStr)

      block <-
        if map.contains("--block") then
          parseDuration(map("--block"))
        else
          Right(Duration.Zero)
      validBlock <-
        if map.contains("--block") && block > duration then
          Left("Minimum block cannot be greater than task duration")
        else
          Right(block)
    yield
      val description = map.getOrElse("--desc", "")
      val mission = SimpleMission(UUID.randomUUID(), name, description)
      new Task( 
        mission,
        priority,
        TaskState.Planned,
        DateInterval(start, validEnd),
        duration,
        Duration.Zero,
         new DivideAbilities(map.contains("--block"), validBlock)
       )
