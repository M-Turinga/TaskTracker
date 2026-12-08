package scheduler

import config.OneDayConfig
import dto.{ISchedulableMission, MissionPriority}
import dto.busy.Busy
import dto.datetime.{DateInterval, TimeInterval}
import dto.routine.Routine
import dto.task.Task

import java.util.UUID

object PlanValidator:
  def validate(container: DaysContainer): Either[String, Unit] =
    container.daysWithPlans.values.toSeq
      .flatMap { day =>
        val fixedIntervals = day.intervals.filter { interval =>
          interval.mission.priority == MissionPriority.fixed_time ||
            interval.mission.priority == MissionPriority.mandatory
        }
        val overloadError =
          if fixedIntervals.map(_.time.minutes).sum > 24 * 60 then
            Seq(s"Mandatory load exceeds one day on ${day.day}")
          else
            Seq.empty

        overloadError ++ fixedIntervals.indices.flatMap { index =>
          ((index + 1) until fixedIntervals.size).flatMap { otherIndex =>
            if ScheduleOperations.overlaps(
                fixedIntervals(index).time,
                fixedIntervals(otherIndex).time
              )
            then Some(s"Overlapping mandatory intervals on ${day.day}")
            else None
          }
        }
      }
      .headOption match
        case Some(error) => Left(error)
        case None => Right(())

  private def intervalInsideWindow(
                                   interval: TimeInterval,
                                   window: TimeInterval
                                 ): Boolean =
    if !window.crossesMidnight then
      !interval.startTime.isBefore(window.startTime) &&
        !interval.endTime.isAfter(window.endTime)
    else if interval.crossesMidnight then
      !interval.startTime.isBefore(window.startTime) &&
        !interval.endTime.isAfter(window.endTime)
    else
      (
        !interval.startTime.isBefore(window.startTime) &&
          !interval.endTime.isBefore(window.startTime)
      ) || (
        !interval.startTime.isAfter(window.endTime) &&
          !interval.endTime.isAfter(window.endTime)
      )

  def validate(
                container: DaysContainer,
                planningPeriod: DateInterval,
                config: OneDayConfig,
                missions: Seq[ISchedulableMission]
              ): Either[String, Unit] =
    if !planningPeriod.isValid then
      Left("Planning period is invalid")
    else if !container.daysWithPlans.keys.forall(planningPeriod.contains) then
      Left("Plan contains a day outside the planning period")
    else
      val originalMissions = missions.map(mission => mission.id -> mission).toMap
      val missionIds = originalMissions.keySet
      val taskTotals = scala.collection.mutable.Map.empty[UUID, Long]
      val daysResult = container.daysWithPlans.toSeq.foldLeft(
        Right(()): Either[String, Unit]
      ) { case (result, (date, day)) =>
        result.flatMap { _ =>
          val allIntervals =
            day.intervals.map(_.time) ++ day.reserveIntervals.map(_.time)
          val overlapsFound = allIntervals.indices.exists { index =>
            ((index + 1) until allIntervals.size).exists { otherIndex =>
              ScheduleOperations.overlaps(
                allIntervals(index),
                allIntervals(otherIndex)
              )
            }
          }

          val taskMinutes = day.intervals.collect {
            case MissionInterval(task: Task, time) =>
              val value = time.minutes
              taskTotals.update(
                task.id,
                taskTotals.getOrElse(task.id, 0L) + value
              )
              value
          }.sum

          val intervalResult = day.intervals.foldLeft(
            Right(()): Either[String, Unit]
          ) { (intervalResult, item) =>
            intervalResult.flatMap { _ =>
              val timeIsValid =
                item.time.isValid &&
                  (item.mission match
                    case _: Task => !item.time.crossesMidnight
                    case _ => true)
              val missionIsKnown =
                missionIds.contains(item.mission.id) ||
                  (item.mission match
                    case busy: Busy => busy.name == "Automatic break"
                    case _ => false)
              val missionMatchesOriginal =
                item.mission match
                  case busy: Busy if busy.name == "Automatic break" =>
                    true
                  case _ =>
                    originalMissions
                      .get(item.mission.id)
                      .exists(sameMission(_, item.mission))
              val missionDateIsValid = item.mission match
                case routine: Routine =>
                  routine.date.contains(date) &&
                    routine.daysOfWeek.contains(date.getDayOfWeek)
                case busy: Busy =>
                  busy.date.contains(date)
                case task: Task =>
                  task.date.contains(date)
              val taskRules = item.mission match
                case task: Task =>
                  val blockMinutes = item.time.minutes
                  val minimumBlock = task.divideAbilities.minBlockHours.toMinutes
                  val blockIsValid =
                    blockMinutes >= minimumBlock ||
                      blockMinutes == task.remainingTime.toMinutes
                  val insideWindow =
                    !item.time.startTime.isBefore(config.dayStart) &&
                      !item.time.endTime.isAfter(config.dayEnd)
                  blockIsValid && insideWindow
                case routine: Routine =>
                  routine.allowedWindow.forall(intervalInsideWindow(item.time, _))
                case _ =>
                  true

              if !timeIsValid then
                Left(s"Invalid interval on $date")
              else if !missionIsKnown then
                Left(s"Unknown mission in plan on $date")
              else if !missionMatchesOriginal then
                Left(s"Plan mission differs from saved mission on $date")
              else if !missionDateIsValid then
                Left(s"Mission is outside its dates on $date")
              else if !taskRules then
                Left(s"Mission constraints are violated on $date")
              else
                Right(())
            }
          }

          val reservesResult = day.reserveIntervals.foldLeft(
            Right(()): Either[String, Unit]
          ) { (reserveResult, reserve) =>
            reserveResult.flatMap { _ =>
              val valid =
                reserve.time.isValid &&
                  !reserve.time.crossesMidnight &&
                  !reserve.time.startTime.isBefore(config.dayStart) &&
                  !reserve.time.endTime.isAfter(config.dayEnd)
              Either.cond(valid, (), s"Invalid reserve on $date")
            }
          }

          if day.isReserved && (day.intervals.nonEmpty ||
            day.reserveIntervals.nonEmpty)
          then
            Left(s"Unavailable day contains intervals: $date")
          else if taskMinutes > config.maximumTaskHoursPerDay.toLong * 60 then
            Left(s"Task load exceeds daily limit on $date")
          else if overlapsFound then
            Left(s"Overlapping intervals on $date")
          else
            intervalResult.flatMap(_ => reservesResult)
        }
      }

      val taskTotalsResult = missions.collect { case task: Task => task }
        .foldLeft(Right(()): Either[String, Unit]) { (result, task) =>
          result.flatMap { _ =>
            val scheduled = taskTotals.getOrElse(task.id, 0L)
            Either.cond(
              scheduled <= task.duration.toMinutes,
              (),
              s"Task placement exceeds duration: ${task.name}"
            )
          }
        }

      daysResult
        .flatMap(_ => taskTotalsResult)
        .flatMap(_ => validate(container))

  private def sameMission(
                          original: ISchedulableMission,
                          planned: ISchedulableMission
                        ): Boolean =
    (original, planned) match
      case (first: Task, second: Task) =>
        first.task == second.task &&
          first.priority == second.priority &&
          first.date == second.date &&
          first.duration == second.duration &&
          first.divideAbilities == second.divideAbilities &&
          first.useReserve == second.useReserve
      case (first: Routine, second: Routine) =>
        first.task == second.task &&
          first.temporarilyDisabled == second.temporarilyDisabled &&
          first.time == second.time &&
          first.date == second.date &&
          first.daysOfWeek == second.daysOfWeek &&
          first.divideAbilities == second.divideAbilities &&
          first.mandatory == second.mandatory &&
          first.allowedWindow == second.allowedWindow
      case (first: Busy, second: Busy) =>
        first.task == second.task &&
          first.date == second.date &&
          first.concreteTime == second.concreteTime
      case _ =>
        false
