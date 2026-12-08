package app.cli.handlers

import app.AppState
import app.cli.{CliCommandResult, CliOutput}
import dto.datetime.{DateInterval, TimeUtils}

object PlanCommandHandler:
  def handles(command: String): Boolean =
    Set("plan", "rebuild", "unavailable", "day", "week", "period", "schedule").contains(command)

  def handle(state: AppState, parts: List[String]): Either[String, CliCommandResult] =
    parts match
      case _ :: start :: end :: Nil if parts.head == "plan" =>
        for
          from <- TimeUtils.parseDate(start)
          to <- TimeUtils.parseDate(end)
          updated <- state.buildPlan(DateInterval(from, to))
        yield CliCommandResult(updated, Some(s"Plan built. Days: ${days(updated)}"), Some(s"Plan building completed: ${days(updated)} days"))
      case _ :: Nil if parts.head == "rebuild" =>
        state.rebuildPlan.map(updated =>
          CliCommandResult(updated, Some("Plan rebuilt"), Some(s"Plan rebuild completed: ${days(updated)} days"))
        )
      case _ :: date :: Nil if parts.head == "unavailable" =>
        for parsed <- TimeUtils.parseDate(date)
        yield CliCommandResult(state.markDayUnavailable(parsed), Some(s"Day marked as unavailable: $parsed"))
      case _ :: date :: Nil if parts.head == "day" =>
        TimeUtils.parseDate(date).map { parsed => CliOutput.showDay(state, parsed); CliCommandResult(state) }
      case _ :: date :: Nil if parts.head == "week" =>
        TimeUtils.parseDate(date).map { parsed => CliOutput.showWeek(state, parsed); CliCommandResult(state) }
      case _ :: Nil if parts.head == "period" =>
        CliOutput.showPeriod(state); Right(CliCommandResult(state))
      case _ :: name :: Nil if parts.head == "schedule" =>
        CliOutput.showTaskSchedule(state, name); Right(CliCommandResult(state))
      case _ if parts.head == "plan" => Left("Usage: plan YYYY-MM-DD YYYY-MM-DD")
      case _ if parts.head == "rebuild" => Left("Usage: rebuild")
      case _ if parts.head == "unavailable" => Left("Usage: unavailable YYYY-MM-DD")
      case _ if parts.head == "day" => Left("Usage: day YYYY-MM-DD")
      case _ if parts.head == "week" => Left("Usage: week YYYY-MM-DD")
      case _ if parts.head == "period" => Left("Usage: period")
      case _ => Left("Usage: schedule TASK_NAME")

  private def days(state: AppState): Int =
    state.plan.map(_.daysWithPlans.size).getOrElse(0)
