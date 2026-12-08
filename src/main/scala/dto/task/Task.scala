package dto.task

import dto.datetime.DateInterval
import dto.task.TaskState
import dto.{DivideAbilities, ISchedulableMission, MissionPriority, SimpleMission}

import java.time.LocalDateTime
import scala.concurrent.duration.FiniteDuration

case class Task(
                 task: SimpleMission,
                 priority: MissionPriority,
                 taskState: TaskState,
                 date: DateInterval,
                 duration: FiniteDuration,
                 timeSpent: FiniteDuration,
                 divideAbilities: DivideAbilities,
                 createdAt: LocalDateTime = LocalDateTime.now(),
                 useReserve: Boolean = false
               ) extends ISchedulableMission:

  def remainingTime: FiniteDuration =
    duration - timeSpent

  def isCompleted: Boolean =
    remainingTime <= scala.concurrent.duration.Duration.Zero




