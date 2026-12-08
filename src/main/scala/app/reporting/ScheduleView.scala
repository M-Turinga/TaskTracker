package app

import dto.task.Task
import dto.MissionPriority
import presentation.TimeCalculator
import presentation.DurationFormatter

object ScheduleView:

  private def intervalMinutes(interval: scheduler.MissionInterval): Long =
    interval.time.minutes

  private def dayLines(day: scheduler.ScheduledDay): Seq[String] =
    val intervals =
      day.reserveIntervals.map { interval =>
        (
          interval.time.startTime,
          interval.time.endTime,
          s"Rest and reserve (${interval.kind})"
        )
      } ++ day.intervals.map { interval =>
        (
          interval.time.startTime,
          interval.time.endTime,
          interval.mission.name
        )
      }

    if day.isReserved then
      Seq("  Day is unavailable")
    else if intervals.isEmpty then
      Seq("  No scheduled intervals")
    else
       intervals.sortBy(_._1).map { case (start, end, name) =>
         s"  $start - $end  $name"
       }

  def daySummary(
                 day: scheduler.ScheduledDay,
                 planningConfig: config.OneDayConfig
               ): String =
    val taskMinutes = day.intervals
      .filter(_.mission.isInstanceOf[Task])
      .map(intervalMinutes)
      .sum

    val mandatoryMinutes = day.intervals
      .filter { interval =>
        interval.mission.priority == MissionPriority.mandatory ||
          interval.mission.priority == MissionPriority.fixed_time
      }
      .map(intervalMinutes)
      .sum

    TimeCalculator.calculateTime(day, planningConfig) match
      case Left(error) =>
        s"  Time summary is unavailable: $error"
      case Right(report) =>
        val freeMinutes = report.freeIntervals.map(_.minutes).sum

        Seq(
          s"  Planned task load: ${DurationFormatter.formatMinutes(taskMinutes)}",
          s"  Mandatory load: ${DurationFormatter.formatMinutes(mandatoryMinutes)}",
          s"  Free unscheduled time: ${DurationFormatter.formatMinutes(freeMinutes)}",
          s"  Available for tasks: ${DurationFormatter.formatMinutes(report.availableForTasksMinutes)}"
        ).mkString(System.lineSeparator())

  def period(state: AppState): String =
    state.plan match
      case None =>
        "Plan has not been built yet"
      case Some(plan) =>
        val period = state.planningPeriod
          .map(interval => s"${interval.startDate} - ${interval.endDate}")
          .getOrElse("unknown")
        val lines = Seq(s"Plan for entire period: $period") ++
          plan.daysWithPlans.keys.toSeq.sorted.flatMap { date =>
            val day = plan.daysWithPlans(date)
            Seq(s"Plan for $date") ++ dayLines(day)
          }
        lines.mkString(System.lineSeparator())

  def task(state: AppState, taskName: String): String =
    state.plan match
      case None =>
        "Plan has not been built yet"
      case Some(plan) =>
        val intervals = plan.daysWithPlans.toSeq
          .sortBy(_._1)
          .flatMap { case (date, day) =>
            day.intervals.collect {
              case interval
                  if interval.mission.name.equalsIgnoreCase(taskName) =>
                (date, interval)
            }
          }
        val lines = Seq(s"Schedule for task: $taskName") ++
          (if intervals.isEmpty then
             Seq("  No scheduled intervals")
           else
             intervals.map { case (date, interval) =>
               s"  $date ${interval.time.startTime} - ${interval.time.endTime}"
             })
        lines.mkString(System.lineSeparator())
