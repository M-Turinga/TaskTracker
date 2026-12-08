package presentation

import config.OneDayConfig
import dto.MissionPriority
import dto.datetime.TimeInterval
import scheduler.ScheduledDay

import java.time.{LocalTime}



object TimeCalculator:

  private final case class Interval(start: Int, end: Int):
    def duration: Int = end - start

    def overlaps(other: Interval): Boolean =
      start < other.end && other.start < end

  private def toMinutes(time: LocalTime): Int =
    time.toSecondOfDay / 60

  private def toInterval(time: TimeInterval): Interval =
    Interval(
      toMinutes(time.startTime),
      toMinutes(time.endTime) +
        (if time.crossesMidnight then 24 * 60 else 0)
    )

  private def toTimeInterval(interval: Interval): TimeInterval =
    TimeInterval(
      LocalTime.ofSecondOfDay(interval.start.toLong * 60),
      LocalTime.ofSecondOfDay(interval.end.toLong * 60)
    )

  private def merge(intervals: List[Interval]): List[Interval] =
    intervals.sortBy(_.start).foldLeft(List.empty[Interval]) {
      case (acc, current) =>
        acc.lastOption match
          case Some(previous) if current.start <= previous.end =>
            acc.init :+ Interval(
              previous.start,
              previous.end.max(current.end)
            )
          case _ =>
            acc :+ current
    }

  private def subtract(
                        window: Interval,
                        occupied: List[Interval]
                      ): List[Interval] =
    occupied.foldLeft(List(window)) { (free, busy) =>
      free.flatMap { interval =>
        if busy.end <= interval.start || busy.start >= interval.end then
          List(interval)
        else
          List(
            Option.when(interval.start < busy.start)(
              Interval(interval.start, busy.start)
            ),
            Option.when(busy.end < interval.end)(
              Interval(busy.end, interval.end)
            )
          ).flatten
      }
    }

  private def validate(day: ScheduledDay): Either[String, Unit] =
    val intervals = day.intervals.toList

    if day.isReserved && intervals.nonEmpty then
      Left(s"${day.day}: reserved day contains scheduled tasks")
    else if intervals.exists { item =>
      val start = toMinutes(item.time.startTime)
      val end = toMinutes(item.time.endTime) +
        (if item.time.crossesMidnight then 24 * 60 else 0)
      start < 0 || end > 1440 || start >= end
    } then
      Left(s"${day.day}: invalid time interval")
    else
      val conflicts = intervals.indices.exists { i =>
        ((i + 1) until intervals.size).exists { j =>
          val a = intervals(i)
          val b = intervals(j)

          a.mission.priority == MissionPriority.fixed_time &&
            b.mission.priority == MissionPriority.fixed_time &&
            (a.mission ne b.mission) &&
            toInterval(a.time).overlaps(toInterval(b.time))
        }
      }

      Either.cond(
        !conflicts,
        (),
        s"${day.day}: overlapping mandatory tasks"
      )

  def calculateTime(
                     day: ScheduledDay,
                     config: OneDayConfig
                   ): Either[String, DayTimeReport] =
    validate(day).flatMap { _ =>
      val window = Interval(
        toMinutes(config.dayStart),
        toMinutes(config.dayEnd)
      )

       val occupiedMissions = merge(
         day.intervals.toList.map(item => toInterval(item.time))
       )
       val occupiedReserves = day.reserveIntervals
         .map(reserve => toInterval(reserve.time))
         .toList
       val occupied = merge(occupiedMissions ++ occupiedReserves)

       val busyMinutes = occupiedMissions.map(_.duration).sum

      val free = if day.isReserved then
        Nil
      else
        subtract(window, occupied).filter(_.duration > 0)

      val freeMinutes = free.map(_.duration).sum
       val reserve = occupiedReserves.map(_.duration).sum
       val taskLimit = config.maximumTaskHoursPerDay * 60

       val available = if day.isReserved then 0 else
         freeMinutes.max(0).min(taskLimit)

      Right(
        DayTimeReport(
          day = day.day,
          dayMinutes = 1440,
          busyMinutes = busyMinutes,
          reserveMinutes = reserve,
          maximumTaskMinutes = taskLimit,
          availableForTasksMinutes = available,
          freeIntervals = free.map(toTimeInterval)
        )
      )
    }

