package app

import dto.busy.Busy
import dto.routine.Routine
import dto.task.Task
import presentation.TimeCalculator
import presentation.DurationFormatter

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.time.LocalDateTime
import scala.concurrent.duration.{Duration, FiniteDuration}
import scala.util.Try

object ReportGenerator:

  private def scheduledMinutes(state: AppState): Long =
    state.plan match
      case None => 0
      case Some(plan) =>
        plan.daysWithPlans.values
          .flatMap(_.intervals)
          .filter(_.mission.isInstanceOf[Task])
           .map(_.time.minutes)
           .sum

  private def reserveMinutes(state: AppState): Long =
    state.plan.toSeq
      .flatMap(_.daysWithPlans.values)
      .flatMap(_.reserveIntervals)
       .map(_.time.minutes)
      .sum

  private def availableMinutes(state: AppState): Long =
    state.plan.toSeq
      .flatMap(_.daysWithPlans.values)
      .flatMap(day => TimeCalculator.calculateTime(day, state.config.planning).toOption)
      .map(_.availableForTasksMinutes.toLong)
      .sum

  def availableMinutesForPeriod(state: AppState): Long =
    availableMinutes(state)

  def scheduledMinutesForPeriod(state: AppState): Long =
    scheduledMinutes(state)

  private def taskMinutesOnDay(day: scheduler.ScheduledDay): Long =
    day.intervals
      .filter(_.mission.isInstanceOf[Task])
       .map(_.time.minutes)
      .sum

  private def dayDistribution(state: AppState): Seq[String] =
    state.plan.toSeq
      .flatMap(_.daysWithPlans.values)
      .sortBy(_.day)
      .map { day =>
        val taskMinutes = taskMinutesOnDay(day)
        val available = TimeCalculator
          .calculateTime(day, state.config.planning)
          .toOption
          .map(_.availableForTasksMinutes)
          .getOrElse(0)
        val limit = state.config.planning.maximumTaskHoursPerDay * 60
        val load = if limit == 0 then 0 else taskMinutes * 100 / limit
        val taskLines = day.intervals.collect {
          case interval if interval.mission.isInstanceOf[Task] =>
            val task = interval.mission.asInstanceOf[Task]
            s"    ${interval.time.startTime}-${interval.time.endTime} " +
               task.name
        }
        (
          Seq(s"  ${day.day}: tasks ${taskMinutes}m, available ${available}m, load ${load}%") ++
            taskLines
        ).mkString(System.lineSeparator())
      }

  private def maximumLoadDays(state: AppState): Seq[String] =
    val loads = state.plan.toSeq
      .flatMap(_.daysWithPlans.values)
      .map { day =>
        val limit = state.config.planning.maximumTaskHoursPerDay * 60
        val minutes = taskMinutesOnDay(day)
        val load = if limit == 0 then 0 else minutes * 100 / limit
        day.day.toString -> load
      }
    loads.maxByOption(_._2) match
      case None => Seq.empty
      case Some((_, maxLoad)) =>
        loads.collect {
          case (day, load) if load == maxLoad => s"  $day: $load%"
        }

  private def taskReasons(state: AppState): Seq[String] =
    state.missions.collect { case task: Task => task }.flatMap { task =>
      val scheduled = scheduledMinutesForTask(state, task)
      val missing = (task.remainingTime.toMinutes - scheduled).max(0)
      val blockingIntervals = state.plan.toSeq
        .flatMap(_.daysWithPlans.toSeq)
        .filter { case (date, _) => task.date.contains(date) }
        .flatMap { case (date, day) =>
          day.intervals.collect {
            case interval if !interval.mission.isInstanceOf[Task] =>
              s"$date ${interval.time.startTime}-${interval.time.endTime} " +
                interval.mission.name
          }
        }
      val reasons = Seq(
        Option.when(task.taskState == dto.task.TaskState.Expired)(
          "deadline expired"
        ),
        Option.when(task.taskState == dto.task.TaskState.Cancelled)("cancelled"),
        Option.when(task.taskState == dto.task.TaskState.DisplacementError)(
          "not enough available time or no suitable continuous interval"
        ),
        Option.when(
          task.taskState != dto.task.TaskState.Done &&
            task.date.endDate.isBefore(java.time.LocalDate.now())
        )("deadline passed"),
        Option.when(
          task.divideAbilities.divisible &&
            task.divideAbilities.minBlockHours.toMinutes >
              state.config.planning.maximumTaskBlockMinutes
        )("minimum block is greater than the maximum block limit"),
        Option.when(
          task.remainingTime.toMinutes >
            state.config.planning.maximumTaskHoursPerDay * 60
        )("remaining duration is greater than the daily task limit"),
        Option.when(
          state.unavailableDays.exists(task.date.contains)
        )("one or more task days are unavailable"),
        Option.when(blockingIntervals.nonEmpty)(
          s"blocking intervals: ${blockingIntervals.take(3).mkString("; ")}"
        ),
        Option.when(missing > 0)(s"$missing minutes are not placed")
      ).flatten

      if reasons.isEmpty then None
      else Some(s"  ${task.task.name}: ${reasons.mkString(", ")}")
    }

  private def deadlineDeficits(state: AppState): Seq[String] =
    state.missions.collect { case task: Task => task }
      .flatMap { task =>
        val missing = (
          task.remainingTime.toMinutes -
            scheduledMinutesForTask(state, task)
        ).max(0)
        if missing > 0 then Some(task.date.endDate -> missing)
        else None
      }
      .groupBy(_._1)
      .toSeq
      .sortBy(_._1)
      .map { case (date, values) =>
        val minutes = values.map(_._2).sum
         s"  До $date дефицит: ${DurationFormatter.format(Duration(minutes, "minutes"))}"
      }

  private def placementSummary(state: AppState): Seq[String] =
    val tasks = state.missions.collect { case task: Task => task }
    val fullyPlaced = tasks.count(task =>
      scheduledMinutesForTask(state, task) >= task.remainingTime.toMinutes
    )
    val partiallyPlaced = tasks.count { task =>
      val scheduled = scheduledMinutesForTask(state, task)
      scheduled > 0 && scheduled < task.remainingTime.toMinutes
    }
    val expired = tasks.count(_.taskState == dto.task.TaskState.Expired)
    val deficit = tasks.map { task =>
      (task.remainingTime.toMinutes - scheduledMinutesForTask(state, task)).max(0)
    }.sum

    Seq(
      s"  Fully placed tasks: $fullyPlaced",
      s"  Partially placed tasks: $partiallyPlaced",
      s"  Expired tasks: $expired",
      s"  Total deficit: ${deficit}m"
    )

  def scheduledMinutesForTask(state: AppState, task: Task): Long =
    state.plan match
      case None => 0
      case Some(plan) =>
        plan.daysWithPlans.values
          .flatMap(_.intervals)
          .filter(_.mission match
            case plannedTask: Task =>
              plannedTask.task.id == task.task.id
            case _ =>
              false
          )
           .map(_.time.minutes)
          .sum

  def unavailableTasks(state: AppState): Seq[(String, String)] =
    state.missions.collect { case task: Task => task }
      .flatMap { task =>
        val scheduled = scheduledMinutesForTask(state, task)
        val remaining = task.remainingTime.toMinutes

        if scheduled < remaining then
          Some(task.task.name -> s"${remaining - scheduled}m")
        else
          None
      }

  def overloadedDays(state: AppState): Seq[String] =
    state.plan.toSeq.flatMap(_.daysWithPlans.values).flatMap { day =>
      val taskMinutes = day.intervals
        .filter(_.mission.isInstanceOf[Task])
         .map(_.time.minutes)
        .sum

      if taskMinutes > state.config.planning.maximumTaskHoursPerDay * 60 then
        Some(s"${day.day}: ${taskMinutes}m")
      else
        None
    }

  def create(state: AppState): String =
    val tasks = state.missions.collect { case task: Task => task }
    val routines = state.missions.collect { case routine: Routine => routine }
    val busies = state.missions.collect { case busy: Busy => busy }

    val totalDuration = tasks.map(_.duration).foldLeft(
      scala.concurrent.duration.Duration.Zero
    )(_ + _)
    val spentDuration = tasks.map(_.timeSpent).foldLeft(
      scala.concurrent.duration.Duration.Zero
    )(_ + _)
    val remainingDuration = totalDuration - spentDuration

    val periodText = state.planningPeriod match
      case Some(period) => s"${period.startDate} - ${period.endDate}"
      case None => "not selected"

    val planText = state.plan match
      case Some(plan) => s"${plan.daysWithPlans.size} days"
      case None => "not built"

    val notPlaced = unavailableTasks(state)
    val overloaded = overloadedDays(state)
    val distribution = dayDistribution(state)
    val reasons = taskReasons(state)
    val placement = placementSummary(state)
    val maximumDays = maximumLoadDays(state)
    val deadlineMissing = deadlineDeficits(state)
    val constraints = Seq(
      s"Daily task limit: ${state.config.planning.maximumTaskHoursPerDay}h",
      s"Task block: ${state.config.planning.minimumTaskBlockMinutes}-" +
        s"${state.config.planning.maximumTaskBlockMinutes}m",
      s"Break: after ${state.config.planning.breakAfterMinutes}m, " +
        s"duration ${state.config.planning.breakDurationMinutes}m",
      s"Daily reserve: ${state.config.planning.dailyReserveMinutes}m",
      s"Period reserve: ${state.config.planning.periodReserveMinutes}m",
      s"Deadline reserve: ${state.config.planning.deadlineReserveDays} days"
    )
    val taskDetails = tasks.map { task =>
      val progress =
        if task.duration.toMinutes == 0 then 0
        else task.timeSpent.toMinutes * 100 / task.duration.toMinutes
      s"  ${task.task.name}: ${task.taskState}, " +
        s"${task.timeSpent.toMinutes}/${task.duration.toMinutes}m ($progress%)"
    }
    val warnings = state.warnings.map(warning => s"  $warning")

    val lines = Seq(
      "TaskTracker report",
      "==================",
      s"Planning period: $periodText",
      s"Planning mode: ${state.config.defaultPlanningMode}",
      "",
      s"Tasks: ${tasks.size}",
      s"Routines: ${routines.size}",
      s"Busy intervals: ${busies.size}",
      s"Total task duration: ${DurationFormatter.format(totalDuration)}",
      s"Completed duration: ${DurationFormatter.format(spentDuration)}",
      s"Remaining duration: ${DurationFormatter.format(remainingDuration)}",
      s"Scheduled task time: ${scheduledMinutes(state)}m",
      s"Available time in period: ${availableMinutes(state)}m",
      s"Reserved time: ${reserveMinutes(state)}m",
      s"Plan: $planText",
      s"Unavailable days: ${state.unavailableDays.size}",
      s"Progress records: ${state.progressHistory.size}",
      "",
      "Applied constraints:",
      constraints.mkString(System.lineSeparator()),
      "",
      "Tasks and progress:",
      if taskDetails.isEmpty then "  none"
      else taskDetails.mkString(System.lineSeparator()),
      "",
      "Placement summary:",
      placement.mkString(System.lineSeparator()),
      "",
      "Distribution by day:",
      if distribution.isEmpty then "  no plan"
      else distribution.mkString(System.lineSeparator()),
      "",
      "Maximum load days:",
      if maximumDays.isEmpty then "  none"
      else maximumDays.mkString(System.lineSeparator()),
      "",
      "Reasons for unplaced tasks:",
      if reasons.isEmpty then "  none"
      else reasons.mkString(System.lineSeparator()),
      "",
      "Deadline deficits:",
      if deadlineMissing.isEmpty then "  none"
      else deadlineMissing.mkString(System.lineSeparator()),
      "",
      "Warnings:",
      if warnings.isEmpty then "  none"
      else warnings.mkString(System.lineSeparator()),
      "",
      "Unplaced tasks:",
      if notPlaced.isEmpty then "  none"
      else notPlaced.map { case (name, minutes) => s"  $name: $minutes missing" }.mkString(
        System.lineSeparator()
      ),
      "Overloaded days:",
      if overloaded.isEmpty then "  none"
      else overloaded.map(day => s"  $day").mkString(System.lineSeparator()),
      ""
    )

    lines.mkString(System.lineSeparator())

  def save(state: AppState): Either[String, String] =
    val report = create(state)
    val fileName = s"report-${LocalDateTime.now().toString.replace(":", "-")}.txt"
    val path = Path.of(state.config.reportDirectory, fileName)

    Try {
      Files.createDirectories(path.getParent)
      Files.writeString(path, report, StandardCharsets.UTF_8)
      path.toString
    }.toEither.left.map(error => s"Cannot save report: ${error.getMessage}")
