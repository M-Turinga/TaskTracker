package app

import dto.ISchedulableMission
import dto.datetime.{MissionTime, TimeInterval}
import dto.busy.Busy
import dto.routine.Routine
import dto.task.{Task, TaskState}
import scheduler.DaysContainer

import java.time.LocalDate
import scala.concurrent.duration.Duration

object StateValidator:
  private def validateMission(
                              mission: ISchedulableMission,
                              history: Seq[ProgressRecord]
                            ): Either[String, Unit] =
    if !mission.date.isValid then
      Left(s"Invalid date interval for mission: ${mission.id}")
    else
      mission match
        case task: Task =>
          val progressStateIsValid =
            task.taskState match
              case TaskState.Done =>
                task.timeSpent == task.duration
              case TaskState.InProgress =>
                task.timeSpent > Duration.Zero &&
                  task.timeSpent < task.duration
              case TaskState.Planned =>
                task.timeSpent == Duration.Zero
              case TaskState.Cancelled =>
                task.timeSpent < task.duration
              case _ =>
                true

          val taskHistory = history.filter(_.taskId == task.task.id)
          val historyIsValid = taskHistory.forall { record =>
            record.completedMinutes >= 0 &&
              record.addedTime >= Duration.Zero &&
              record.completedMinutes <= record.addedTime.toMinutes
          }
          val historyCompletedMinutes =
            taskHistory.map(_.completedMinutes).sum
          val historyMatchesTimeSpent =
            historyCompletedMinutes <= task.timeSpent.toMinutes

          if task.duration <= Duration.Zero then
            Left(s"Task duration must be positive: ${task.task.name}")
          else if task.timeSpent < Duration.Zero ||
            task.timeSpent > task.duration
          then
            Left(s"Invalid completed time for task: ${task.task.name}")
          else if task.divideAbilities.minBlockHours < Duration.Zero ||
            task.divideAbilities.minBlockHours > task.duration
          then
            Left(s"Invalid minimum block for task: ${task.task.name}")
          else if !task.divideAbilities.divisible &&
            task.divideAbilities.minBlockHours > task.remainingTime
          then
            Left(
              s"Minimum block is greater than remaining time: ${task.task.name}"
            )
          else if !progressStateIsValid then
            Left(s"Invalid task state for progress: ${task.task.name}")
          else if !historyIsValid then
            Left(s"Invalid progress history for task: ${task.task.name}")
          else if !historyMatchesTimeSpent then
            Left(
              s"Progress history exceeds completed time for task: ${task.task.name}"
            )
          else
            Right(())

        case routine: Routine =>
          val timeIsValid = routine.time match
            case MissionTime.FixedInterval(interval) =>
              interval.isValid
            case MissionTime.Duration(duration) =>
              duration > Duration.Zero &&
                duration <= Duration(24, scala.concurrent.duration.HOURS)

          val windowIsValid = routine.allowedWindow.forall(_.isValid)
          val blockIsValid =
            if routine.divideAbilities.minBlockHours < Duration.Zero then
              false
            else
              routine.time match
                case MissionTime.Duration(duration) =>
                  routine.divideAbilities.minBlockHours <= duration
                case MissionTime.FixedInterval(interval) =>
                  val minutes = interval.minutes
                  routine.divideAbilities.minBlockHours <=
                    Duration(minutes, scala.concurrent.duration.MINUTES)

          if !timeIsValid then
            Left(s"Invalid routine time: ${routine.task.name}")
          else if !windowIsValid then
            Left(s"Invalid routine allowed window: ${routine.task.name}")
          else if !blockIsValid then
            Left(s"Invalid routine minimum block: ${routine.task.name}")
          else
            Right(())

        case busy: Busy =>
          if !busy.concreteTime.isValid then
            Left(s"Invalid busy interval: ${busy.task.name}")
          else
            Right(())

  private def validatePlan(
                           state: AppState,
                           savedPlan: DaysContainer
                         ): Either[String, Unit] =
    state.planningPeriod match
      case None =>
        Left("Saved plan exists without a planning period")
      case Some(period) =>
        scheduler.Scheduler.validate(
          savedPlan,
          period,
          state.config.planning,
          state.missions
        )

  def validate(state: AppState): Either[String, Unit] =
    val periodCheck = state.planningPeriod match
      case None => Right(())
      case Some(period) =>
        Either.cond(period.isValid, (), "Invalid planning period")

    periodCheck.flatMap { _ =>
      state.missions.foldLeft(
        Right(()): Either[String, Unit]
      ) { (result, mission) =>
        result.flatMap(_ => validateMission(mission, state.progressHistory))
      }
    }.flatMap { _ =>
      state.progressHistory.foldLeft(
        Right(()): Either[String, Unit]
      ) { (result, record) =>
        result.flatMap { _ =>
          Either.cond(
            state.missions.exists(mission => mission.id == record.taskId),
            (),
            s"Progress references an unknown task: ${record.taskId}"
          )
        }
      }
    }.flatMap { _ =>
      state.plan match
        case None => Right(())
        case Some(savedPlan) => validatePlan(state, savedPlan)
    }.flatMap { _ =>
      val scheduledByTask = state.plan.toSeq
        .flatMap(_.daysWithPlans.values)
        .flatMap(_.intervals)
        .collect {
          case item if item.mission.isInstanceOf[Task] =>
            val task = item.mission.asInstanceOf[Task]
             task.task.id -> item.time.minutes
        }
        .groupMapReduce(_._1)(_._2)(_ + _)

      state.missions.collect { case task: Task => task }
        .foldLeft(Right(()): Either[String, Unit]) { (result, task) =>
          result.flatMap { _ =>
            val scheduled = scheduledByTask.getOrElse(task.task.id, 0L)
            val remaining = task.remainingTime.toMinutes
            val today = LocalDate.now()

            val valid =
              if task.taskState == TaskState.Cancelled then
                task.timeSpent < task.duration && scheduled == 0
              else if remaining <= 0 then
                task.taskState == TaskState.Done
              else if task.date.endDate.isBefore(today) then
                task.taskState == TaskState.Expired
              else if task.taskState == TaskState.DisplacementError then
                state.plan.nonEmpty && scheduled < remaining
              else if task.timeSpent > Duration.Zero then
                task.taskState == TaskState.InProgress
              else
                task.taskState == TaskState.Planned

            Either.cond(
              valid,
              (),
              s"Task state does not match progress or plan: ${task.task.name}"
            )
          }
        }
    }
