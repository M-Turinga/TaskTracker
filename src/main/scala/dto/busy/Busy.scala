package dto.busy

import dto.{ISchedulableMission, MissionPriority, SimpleMission}
import dto.datetime.{DateInterval, TimeInterval}

/**
 * Разовый занятый интервал
 * @param task общие поля для любой задачи
 * @param concreteTime конкретные сроки начала/конца для интервала
 */
case class Busy(
                 task: SimpleMission,
                 date: DateInterval,
                 concreteTime: TimeInterval
               ) extends ISchedulableMission:
  override def priority: MissionPriority = 
    MissionPriority.fixed_time
