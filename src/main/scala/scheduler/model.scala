package scheduler

import dto.ISchedulableMission
import dto.datetime.TimeInterval

import java.time.LocalDate

type Missions = Seq[ISchedulableMission]

/**
 * Интервал, находящийся в определённом дне.
 * @param mission конкретная задача пользователя
 * @param time время, на котором располагается задание в пределах дня
 */
case class MissionInterval(
                            mission: ISchedulableMission,
                            time: TimeInterval
                          )

enum ReserveKind:
  case Daily
  case Period

case class ReserveInterval(
                            time: TimeInterval,
                            kind: ReserveKind
                          )

/**
 * День, в котором хранятся все запланированные на него дела
 * @param day конкретная дата, на которой имеется >=1 дела
 * @param isReserved Если день зарезервирован, в нём не может быть задач
 * @param intervals занятое время на этот день
 */
case class ScheduledDay(
                          day: LocalDate,
                          isReserved: Boolean,
                          intervals: Seq[MissionInterval],
                          reserveIntervals: Seq[ReserveInterval] = Seq.empty
                        )
/**
 * Хранилище всех дней, на которые имеются планы
 * @param days список всех дней с планами
 */
case class DaysContainer(
                           daysWithPlans: Map[LocalDate, ScheduledDay],
                           reserveWarnings: Seq[String] = Seq.empty
                         )
