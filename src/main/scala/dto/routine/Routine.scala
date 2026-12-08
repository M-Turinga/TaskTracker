package dto.routine

import dto.datetime.{DateInterval, MissionTime}
import dto.{DivideAbilities, ISchedulableMission, MissionPriority, SimpleMission}

import java.time.DayOfWeek

case class Routine(
                   task: SimpleMission,
                   temporarilyDisabled: Boolean,
                   time: MissionTime,
                   date: DateInterval,
                   daysOfWeek: Set[DayOfWeek],
                   divideAbilities: DivideAbilities,
                   mandatory: Boolean = true,
                   allowedWindow: Option[dto.datetime.TimeInterval] = None
  ) extends ISchedulableMission:
  override def priority: MissionPriority =
    if mandatory then MissionPriority.mandatory
    else MissionPriority.normal
