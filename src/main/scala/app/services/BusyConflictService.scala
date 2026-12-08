package app.services

import dto.busy.Busy
import dto.datetime.TimeInterval
import scheduler.DaysContainer

import java.time.{LocalDate, LocalTime}

object BusyConflictService:
  def conflictsWithPlan(
                        busy: Busy,
                        plan: DaysContainer
                      ): Boolean =
    busyParts(busy).exists { case (day, busyInterval) =>
      plan.daysWithPlans
        .get(day)
        .exists(_.intervals.exists(planned =>
          overlaps(busyInterval, planned.time)
        ))
    }

  def removeBusyFromPlan(
                         plan: DaysContainer,
                         busy: Busy
                       ): DaysContainer =
    plan.copy(
      daysWithPlans = plan.daysWithPlans.map { case (date, day) =>
        date -> day.copy(
          intervals = day.intervals.filterNot(_.mission.id == busy.id)
        )
      }
    )

  private def overlaps(first: TimeInterval, second: TimeInterval): Boolean =
    first.startTime.isBefore(second.endTime) &&
      second.startTime.isBefore(first.endTime)

  private def busyParts(busy: Busy): Seq[(LocalDate, TimeInterval)] =
    if busy.concreteTime.crossesMidnight then
      Seq(
        busy.date.startDate ->
          TimeInterval(
            busy.concreteTime.startTime,
            LocalTime.MIDNIGHT,
            allowCrossingMidnight = true
          ),
        busy.date.startDate.plusDays(1) ->
          TimeInterval(
            LocalTime.MIDNIGHT,
            busy.concreteTime.endTime,
            allowCrossingMidnight = true
          )
      )
    else
      Seq(busy.date.startDate -> busy.concreteTime)
