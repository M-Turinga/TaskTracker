package scheduler

import config.OneDayConfig
import dto.{DivideAbilities, SimpleMission}
import dto.busy.Busy
import dto.datetime.{DateInterval, MissionTime, TimeInterval}
import dto.routine.Routine
import dto.task.{Task, TaskState}
import org.scalatest.funsuite.AnyFunSuite

import java.time.{DayOfWeek, LocalDate, LocalTime}
import java.util.UUID
import scala.concurrent.duration.{Duration, FiniteDuration}

class SchedulerValidationTest extends AnyFunSuite:

  private val firstDay = LocalDate.parse("2026-09-01")
  private val lastDay = LocalDate.parse("2026-09-03")

  private val config = OneDayConfig(
    LocalTime.of(7, 0),
    LocalTime.of(23, 30),
    6,
    30,
    180,
    120,
    20,
    60,
    0
  )

  private def task(
                   name: String = "Task",
                   duration: FiniteDuration = Duration(2, "hours"),
                   minBlock: FiniteDuration = Duration(30, "minutes"),
                   divisible: Boolean = true
                 ): Task =
    Task(
      SimpleMission(UUID.randomUUID(), name, ""),
      dto.MissionPriority.normal,
      TaskState.Planned,
      DateInterval(firstDay, lastDay),
      duration,
      Duration.Zero,
      DivideAbilities(divisible, minBlock)
    )

  private def container(
                         date: LocalDate,
                         intervals: Seq[MissionInterval] = Seq.empty,
                         reserves: Seq[ReserveInterval] = Seq.empty,
                         reserved: Boolean = false
                       ): DaysContainer =
    DaysContainer(
      Map(date -> ScheduledDay(date, reserved, intervals, reserves))
    )

  private def interval(
                       mission: dto.ISchedulableMission,
                       start: String,
                       end: String
                     ): MissionInterval =
    MissionInterval(
      mission,
      TimeInterval(LocalTime.parse(start), LocalTime.parse(end))
    )

  test("rejects a plan day outside the planning period"):
    val plannedTask = task()
    val outsideDay = firstDay.minusDays(1)

    val result = Scheduler.validate(
      container(outsideDay, Seq(interval(plannedTask, "08:00", "09:00"))),
      DateInterval(firstDay, lastDay),
      config,
      Seq(plannedTask)
    )

    assert(result.isLeft)

  test("rejects a task interval outside the working window"):
    val plannedTask = task()

    val result = Scheduler.validate(
      container(
        firstDay,
        Seq(interval(plannedTask, "06:00", "07:00"))
      ),
      DateInterval(firstDay, lastDay),
      config,
      Seq(plannedTask)
    )

    assert(result.isLeft)

  test("rejects a routine interval outside its allowed window"):
    val routine = Routine(
      SimpleMission(UUID.randomUUID(), "Food", ""),
      false,
      MissionTime.Duration(Duration(1, "hours")),
      DateInterval(firstDay, lastDay),
      Set(DayOfWeek.TUESDAY),
      DivideAbilities(true, Duration(30, "minutes")),
      allowedWindow = Some(
        TimeInterval(LocalTime.of(10, 0), LocalTime.of(12, 0))
      )
    )

    val result = Scheduler.validate(
      container(
        firstDay,
        Seq(interval(routine, "08:00", "09:00"))
      ),
      DateInterval(firstDay, lastDay),
      config,
      Seq(routine)
    )

    assert(result.isLeft)

  test("rejects a task block shorter than its minimum"):
    val plannedTask = task(minBlock = Duration(1, "hours"))

    val result = Scheduler.validate(
      container(
        firstDay,
        Seq(interval(plannedTask, "08:00", "08:30"))
      ),
      DateInterval(firstDay, lastDay),
      config,
      Seq(plannedTask)
    )

    assert(result.isLeft)

  test("rejects an invalid reserve"):
    val plannedTask = task()
    val reserve = ReserveInterval(
      TimeInterval(LocalTime.of(6, 0), LocalTime.of(7, 0)),
      ReserveKind.Daily
    )

    val result = Scheduler.validate(
      container(firstDay, reserves = Seq(reserve)),
      DateInterval(firstDay, lastDay),
      config,
      Seq(plannedTask)
    )

    assert(result.isLeft)

  test("rejects overlapping tasks and reserves"):
    val firstTask = task("First")
    val secondTask = task("Second")
    val reserve = ReserveInterval(
      TimeInterval(LocalTime.of(9, 0), LocalTime.of(10, 0)),
      ReserveKind.Daily
    )

    val result = Scheduler.validate(
      container(
        firstDay,
        Seq(
          interval(firstTask, "08:00", "10:00"),
          interval(secondTask, "09:00", "11:00")
        ),
        Seq(reserve)
      ),
      DateInterval(firstDay, lastDay),
      config,
      Seq(firstTask, secondTask)
    )

    assert(result.isLeft)

  test("rejects task load above the daily limit"):
    val firstTask = task("First", Duration(4, "hours"))
    val secondTask = task("Second", Duration(4, "hours"))

    val result = Scheduler.validate(
      container(
        firstDay,
        Seq(
          interval(firstTask, "08:00", "12:00"),
          interval(secondTask, "12:00", "16:00")
        )
      ),
      DateInterval(firstDay, lastDay),
      config,
      Seq(firstTask, secondTask)
    )

    assert(result.isLeft)

  test("rejects placement greater than task duration"):
    val plannedTask = task(duration = Duration(1, "hours"))

    val result = Scheduler.validate(
      container(
        firstDay,
        Seq(interval(plannedTask, "08:00", "10:00"))
      ),
      DateInterval(firstDay, lastDay),
      config,
      Seq(plannedTask)
    )

    assert(result.isLeft)

  test("ignores a busy interval outside the planning period"):
    val plannedTask = task()
    val outsideBusy = Busy(
      SimpleMission(UUID.randomUUID(), "Outside meeting", ""),
      DateInterval(firstDay.minusDays(1)),
      TimeInterval(LocalTime.of(10, 0), LocalTime.of(11, 0))
    )

    val plan = Scheduler.schedule(
      Seq(plannedTask, outsideBusy),
      DateInterval(firstDay, lastDay),
      config,
      None
    )

    assert(plan.daysWithPlans.keySet == Set(firstDay, firstDay.plusDays(1), lastDay))
    assert(
      !plan.daysWithPlans.values
        .flatMap(_.intervals)
        .exists(_.mission == outsideBusy)
    )

  test("does not create free task time after the working day"):
    val longTask = task(
      duration = Duration(16, "hours") + Duration(45, "minutes")
    )
    val lateBusy = Busy(
      SimpleMission(UUID.randomUUID(), "Late meeting", ""),
      DateInterval(firstDay),
      TimeInterval(LocalTime.of(23, 45), LocalTime.of(23, 59))
    )
    val longDayConfig = config.copy(
      maximumTaskHoursPerDay = 24,
      maximumTaskBlockMinutes = 24 * 60,
      breakAfterMinutes = 24 * 60,
      dailyReserveMinutes = 0
    )

    val plan = Scheduler.schedule(
      Seq(longTask, lateBusy),
      DateInterval(firstDay, firstDay),
      longDayConfig,
      None
    )

    val taskIntervals = plan.daysWithPlans.values
      .flatMap(_.intervals)
      .collect {
        case MissionInterval(_: Task, time) => time
      }

    assert(taskIntervals.forall(_.endTime.compareTo(longDayConfig.dayEnd) <= 0))

  test("plans a routine with an overnight allowed window"):
    val routine = Routine(
      SimpleMission(UUID.randomUUID(), "Night food", ""),
      false,
      MissionTime.Duration(Duration(2, "hours")),
      DateInterval(firstDay),
      DayOfWeek.values().toSet,
      DivideAbilities(true, Duration(30, "minutes")),
      allowedWindow = Some(
        TimeInterval(
          LocalTime.of(22, 0),
          LocalTime.of(2, 0),
          allowCrossingMidnight = true
        )
      )
    )

    val plan = Scheduler.schedule(
      Seq(routine),
      DateInterval(firstDay, firstDay),
      config,
      None
    )

    val routineMinutes = plan.daysWithPlans.values
      .flatMap(_.intervals)
      .collect {
        case MissionInterval(plannedRoutine: Routine, time)
            if plannedRoutine.task.id == routine.task.id =>
          java.time.Duration.between(
            time.startTime,
            time.endTime
          ).toMinutes + (if time.crossesMidnight then 24 * 60 else 0)
      }
      .sum

    assert(routineMinutes == 120)
    assert(
      Scheduler.validate(
        plan,
        DateInterval(firstDay, firstDay),
        config,
        Seq(routine)
      ).isRight
    )

  test("warns when a duration routine is only partially placed"):
    val routine = Routine(
      SimpleMission(UUID.randomUUID(), "Long food", ""),
      false,
      MissionTime.Duration(Duration(3, "hours")),
      DateInterval(firstDay),
      DayOfWeek.values().toSet,
      DivideAbilities(true, Duration(30, "minutes")),
      allowedWindow = Some(
        TimeInterval(LocalTime.of(10, 0), LocalTime.of(11, 0))
      )
    )

    val plan = Scheduler.schedule(
      Seq(routine),
      DateInterval(firstDay, firstDay),
      config,
      None
    )

    assert(
      plan.reserveWarnings.exists(
        _.contains("Routine 'Long food' could not be placed completely")
      )
    )

  test("does not warn when a routine fills several free intervals"):
    val routine = Routine(
      SimpleMission(UUID.randomUUID(), "Split food", ""),
      false,
      MissionTime.Duration(Duration(1, "hours")),
      DateInterval(firstDay),
      DayOfWeek.values().toSet,
      DivideAbilities(true, Duration(30, "minutes")),
      allowedWindow = Some(
        TimeInterval(LocalTime.of(7, 0), LocalTime.of(8, 30))
      )
    )
    val busy = Busy(
      SimpleMission(UUID.randomUUID(), "Short meeting", ""),
      DateInterval(firstDay),
      TimeInterval(LocalTime.of(7, 30), LocalTime.of(8, 0))
    )

    val plan = Scheduler.schedule(
      Seq(routine, busy),
      DateInterval(firstDay, firstDay),
      config,
      None
    )

    assert(
      !plan.reserveWarnings.exists(
        _.contains("Routine 'Split food' could not be placed completely")
      )
    )

  test("does not overlap daily and period reserves"):
    val reserveConfig = config.copy(
      dailyReserveMinutes = 60,
      periodReserveMinutes = 120
    )

    val plan = Scheduler.schedule(
      Seq.empty,
      DateInterval(firstDay, lastDay),
      reserveConfig,
      None
    )

    val hasOverlap = plan.daysWithPlans.values.exists { day =>
      val reserves = day.reserveIntervals
      reserves.indices.exists { index =>
        ((index + 1) until reserves.size).exists { otherIndex =>
          val first = reserves(index).time
          val second = reserves(otherIndex).time
          first.startTime.isBefore(second.endTime) &&
            second.startTime.isBefore(first.endTime)
        }
      }
    }

    assert(!hasOverlap)
