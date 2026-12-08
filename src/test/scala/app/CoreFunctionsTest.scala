package app

import app.cli.handlers.RoutineCommandHandler
import config.{AppConfig, OneDayConfig}
import dto.{DivideAbilities, SimpleMission}
import dto.datetime.{DateInterval, MissionTime, TimeInterval}
import dto.busy.Busy
import dto.routine.Routine
import dto.datetime.TimeInterval
import dto.task.{Task, TaskState}
import org.scalatest.funsuite.AnyFunSuite

import java.nio.file.Files
import java.nio.charset.StandardCharsets
import java.time.{DayOfWeek, LocalDate, LocalTime}
import java.util.UUID
import scala.concurrent.duration.Duration

class CoreFunctionsTest extends AnyFunSuite:

  private val config = AppConfig(
    OneDayConfig(
      LocalTime.of(7, 0),
      LocalTime.of(23, 30),
      6,
      30,
      180,
      120,
      20,
      60,
      1
    ),
    "early",
    "planner.log",
    "planner-state.json",
    "reports",
    Map("low" -> 10, "normal" -> 20, "high" -> 30, "critical" -> 40)
  )

  private def task: Task =
    Task(
      SimpleMission(UUID.randomUUID(), "Study", "Test task"),
      dto.MissionPriority.high,
      TaskState.Planned,
      DateInterval(
        LocalDate.parse("2026-09-01"),
        LocalDate.parse("2026-09-03")
      ),
      Duration(2, "hours"),
      Duration.Zero,
      DivideAbilities(true, Duration(30, "minutes"))
    )

  test("builds a plan and puts a task into a free interval"):
    val state = AppState(config).addMission(task)

    val result = state.buildPlan(
      DateInterval(
        LocalDate.parse("2026-09-01"),
        LocalDate.parse("2026-09-03")
      )
    )

    assert(result.isRight)
    assert(result.toOption.get.plan.nonEmpty)
    assert(
      result.toOption.get.plan.get.daysWithPlans.values
        .flatMap(_.intervals)
        .exists(_.mission.isInstanceOf[Task])
    )

  test("period view shows the complete selected period"):
    val state = AppState(config)
      .addMission(task)
      .buildPlan(DateInterval(
        LocalDate.parse("2026-09-01"),
        LocalDate.parse("2026-09-03")
      ))
      .toOption
      .get

    val output = ScheduleView.period(state)

    assert(output.contains("Plan for entire period: 2026-09-01 - 2026-09-03"))
    assert(output.contains("Plan for 2026-09-01"))
    assert(output.contains("Plan for 2026-09-02"))
    assert(output.contains("Plan for 2026-09-03"))

  test("task schedule view shows selected task intervals"):
    val state = AppState(config)
      .addMission(task)
      .buildPlan(DateInterval(
        LocalDate.parse("2026-09-01"),
        LocalDate.parse("2026-09-03")
      ))
      .toOption
      .get

    val output = ScheduleView.task(state, "Study")

    assert(output.startsWith("Schedule for task: Study"))
    assert(output.contains("2026-09-01"))
    assert(!output.contains("No scheduled intervals"))

  test("adds daily reserve as a separate interval and includes it in the report"):
    val result = AppState(config)
      .addMission(task)
      .buildPlan(DateInterval(
        LocalDate.parse("2026-09-01"),
        LocalDate.parse("2026-09-01")
      ))
      .toOption
      .get

    val plannedDay = result.plan.get.daysWithPlans.values.head

    assert(plannedDay.reserveIntervals.nonEmpty)
    assert(ReportGenerator.create(result).contains("Reserved time: 60m"))

  test("allows a selected task to use the daily reserve"):
    val longTask = task.copy(
      date = DateInterval(
        LocalDate.parse("2026-09-01"),
        LocalDate.parse("2026-09-01")
      ),
      duration = Duration(16, "hours"),
      divideAbilities = DivideAbilities(false, Duration.Zero),
      useReserve = true
    )
    val reserveConfig = config.copy(
      planning = config.planning.copy(
        maximumTaskHoursPerDay = 24,
        deadlineReserveDays = 0
      )
    )

    val result = AppState(reserveConfig)
      .addMission(longTask)
      .buildPlan(DateInterval(
        LocalDate.parse("2026-09-01"),
        LocalDate.parse("2026-09-01")
      ))
      .toOption
      .get

    assert(result.plan.get.daysWithPlans.values
      .flatMap(_.intervals)
      .exists(_.mission.isInstanceOf[Task]))
    assert(result.plan.get.daysWithPlans.values
      .forall(_.reserveIntervals.isEmpty))

  test("does not place reserve on an unavailable day"):
    val day = LocalDate.parse("2026-09-01")
    val result = AppState(config)
      .markDayUnavailable(day)
      .buildPlan(DateInterval(day, day))
      .toOption
      .get

    assert(result.plan.get.daysWithPlans(day).isReserved)
    assert(result.plan.get.daysWithPlans(day).reserveIntervals.isEmpty)

  test("reports cancelled blocks when a planned day becomes unavailable"):
    val day = LocalDate.parse("2026-09-01")
    val planned = AppState(config)
      .addMission(task)
      .buildPlan(DateInterval(day, day))
      .toOption
      .get
    val updated = planned.markDayUnavailable(day)

    assert(updated.plan.isEmpty)
    assert(updated.warnings.exists(_.contains("Cancelled blocks:")))
    assert(updated.warnings.exists(_.contains("Returned time:")))
    assert(updated.warnings.exists(_.contains("Study")))

  test("adds a warning when daily reserve cannot be placed"):
    val day = LocalDate.parse("2026-09-01")
    val narrowConfig = config.copy(
      planning = config.planning.copy(
        dayEnd = LocalTime.of(7, 30),
        dailyReserveMinutes = 60,
        deadlineReserveDays = 0
      )
    )
    val result = AppState(narrowConfig)
      .buildPlan(DateInterval(day, day))
      .toOption
      .get

    assert(result.warnings.exists(_.contains("Daily reserve")))

  test("adds a warning when period reserve cannot be placed"):
    val day = LocalDate.parse("2026-09-01")
    val narrowConfig = config.copy(
      planning = config.planning.copy(
        dayEnd = LocalTime.of(8, 0),
        dailyReserveMinutes = 0,
        periodReserveMinutes = 120,
        deadlineReserveDays = 0
      )
    )
    val result = AppState(narrowConfig)
      .buildPlan(DateInterval(day, day))
      .toOption
      .get

    assert(result.warnings.exists(_.contains("Period reserve")))

  test("distributes period reserve between available days"):
    val firstDay = LocalDate.parse("2026-09-01")
    val lastDay = LocalDate.parse("2026-09-02")
    val reserveConfig = config.copy(
      planning = config.planning.copy(
        dailyReserveMinutes = 0,
        periodReserveMinutes = 120,
        deadlineReserveDays = 0
      )
    )
    val result = AppState(reserveConfig)
      .buildPlan(DateInterval(firstDay, lastDay))
      .toOption
      .get

    val daysWithReserve = result.plan.get.daysWithPlans.values
      .count(_.reserveIntervals.nonEmpty)

    assert(daysWithReserve == 2)

  test("does not place more than the daily task limit"):
    val limitedConfig = config.copy(
      planning = config.planning.copy(
        maximumTaskHoursPerDay = 1,
        dailyReserveMinutes = 0
      )
    )
    val state = AppState(limitedConfig).addMission(task)

    val result = state.buildPlan(
      DateInterval(
        LocalDate.parse("2026-09-01"),
        LocalDate.parse("2026-09-03")
      )
    )

    val plannedMinutesByDay = result.toOption.get.plan.get.daysWithPlans.values
      .map { day =>
        day.intervals
          .filter(_.mission.isInstanceOf[Task])
          .map(interval =>
            java.time.Duration.between(
              interval.time.startTime,
              interval.time.endTime
            ).toMinutes
          )
          .sum
      }

    assert(plannedMinutesByDay.forall(_ <= 60))

  test("adds an automatic break after a long task block"):
    val breakConfig = config.copy(
      planning = config.planning.copy(
        breakAfterMinutes = 60,
        breakDurationMinutes = 15
      )
    )
    val state = AppState(breakConfig).addMission(task)

    val result = state.buildPlan(
      DateInterval(
        LocalDate.parse("2026-09-01"),
        LocalDate.parse("2026-09-03")
      )
    )

    val intervals = result.toOption.get.plan.get.daysWithPlans.values
      .flatMap(_.intervals)

    assert(intervals.exists(_.mission match
      case busy: dto.busy.Busy => busy.task.name == "Automatic break"
      case _ => false
    ))

  test("balanced mode distributes tasks between days"):
    val firstTask = task
    val secondTask = task.copy(
      task = task.task.copy(
        id = UUID.randomUUID(),
        name = "Second"
      )
    )
    val balancedConfig = config.copy(defaultPlanningMode = "balanced")
    val state = AppState(balancedConfig)
      .addMission(firstTask)
      .addMission(secondTask)

    val result = state.buildPlan(
      DateInterval(
        LocalDate.parse("2026-09-01"),
        LocalDate.parse("2026-09-03")
      )
    )

    val plannedDays = result.toOption.get.plan.get.daysWithPlans.values
      .filter(_.intervals.exists(_.mission.isInstanceOf[Task]))
      .size

    assert(plannedDays >= 2)

  test("sorts tasks with a smaller time slack first"):
    val firstCreated = task.copy(
      task = task.task.copy(
        id = UUID.randomUUID(),
        name = "First",
        createdAt = java.time.LocalDateTime.of(2026, 1, 1, 10, 0)
      ),
      duration = Duration(3, "hours")
    )
    val secondCreated = task.copy(
      task = task.task.copy(
        id = UUID.randomUUID(),
        name = "Second",
        createdAt = java.time.LocalDateTime.of(2026, 1, 2, 10, 0)
      ),
      duration = Duration(1, "hours")
    )
    val result = AppState(config)
      .addMission(firstCreated)
      .addMission(secondCreated)
      .buildPlan(DateInterval(
        LocalDate.parse("2026-09-01"),
        LocalDate.parse("2026-09-01")
      ))

    val firstPlanned = result.toOption.get.plan.get.daysWithPlans
      .values
      .flatMap(_.intervals)
      .collectFirst { case interval: scheduler.MissionInterval =>
        interval.mission.asInstanceOf[Task].task.name
      }

    assert(firstPlanned.contains("First"))

  test("recognizes an interval that crosses midnight"):
    val interval = TimeInterval(
      LocalTime.of(23, 30),
      LocalTime.of(7, 30),
      allowCrossingMidnight = true
    )

    assert(interval.crossesMidnight)
    assert(interval.isValid)

  test("rejects overlapping mandatory routines"):
    val first = Routine(
      SimpleMission(UUID.randomUUID(), "First routine", ""),
      false,
      MissionTime.FixedInterval(
        TimeInterval(LocalTime.of(10, 0), LocalTime.of(12, 0))
      ),
      DateInterval(LocalDate.parse("2026-09-01")),
      Set(DayOfWeek.TUESDAY),
      DivideAbilities(false, Duration.Zero)
    )
    val second = Routine(
      SimpleMission(UUID.randomUUID(), "Second routine", ""),
      false,
      MissionTime.FixedInterval(
        TimeInterval(LocalTime.of(11, 0), LocalTime.of(13, 0))
      ),
      DateInterval(LocalDate.parse("2026-09-01")),
      Set(DayOfWeek.TUESDAY),
      DivideAbilities(false, Duration.Zero)
    )

    val result = AppState(config)
      .addMission(first)
      .addMission(second)
      .buildPlan(DateInterval(
        LocalDate.parse("2026-09-01"),
        LocalDate.parse("2026-09-01")
      ))

    assert(result.isLeft)

  test("updates progress and marks a completed task as done"):
    val state = AppState(config)
      .addMission(task)
      .buildPlan(DateInterval(
        LocalDate.parse("2026-09-01"),
        LocalDate.parse("2026-09-03")
      ))
      .toOption
      .get

    val result = state.updateTaskProgress("Study", Duration(2, "hours"))

    assert(result.isRight)
    val updatedTask = result.toOption.get.missions.head.asInstanceOf[Task]
    assert(updatedTask.taskState == TaskState.Done)
    assert(updatedTask.remainingTime == Duration.Zero)
    assert(result.toOption.get.progressHistory.size == 1)

  test("keeps completed intervals when the plan is rebuilt"):
    val planned = AppState(config)
      .addMission(task)
      .buildPlan(DateInterval(
        LocalDate.parse("2026-09-01"),
        LocalDate.parse("2026-09-03")
      ))
      .toOption
      .get

    val progressed = planned
      .updateTaskProgress("Study", Duration(1, "hours"))
      .toOption
      .get
    val rebuilt = progressed.rebuildPlan.toOption.get
    val taskIntervals = rebuilt.plan.get.daysWithPlans.values
      .flatMap(_.intervals)
      .collect {
        case interval
            if interval.mission match
              case plannedTask: Task =>
                plannedTask.task.name == "Study"
              case _ =>
                false
          =>
          interval.time
      }

    val totalMinutes = taskIntervals.map(interval =>
      java.time.Duration.between(
        interval.startTime,
        interval.endTime
      ).toMinutes
    ).sum

    assert(totalMinutes == 120)
    assert(taskIntervals.exists(_.startTime == LocalTime.of(7, 0)))

  test("does not count future blocks as completed"):
    val today = LocalDate.now()
    val yesterday = today.minusDays(1)
    val tomorrow = today.plusDays(1)
    val futureTask = task.copy(
      task = task.task.copy(
        id = UUID.randomUUID(),
        name = "Future task"
      ),
      date = DateInterval(yesterday, tomorrow),
      duration = Duration(2, "hours")
    )
    val limitedConfig = config.copy(
      planning = config.planning.copy(
        maximumTaskHoursPerDay = 1,
        dailyReserveMinutes = 0,
        deadlineReserveDays = 0
      )
    )
    val planned = AppState(limitedConfig)
      .markDayUnavailable(today)
      .addMission(futureTask)
      .buildPlan(DateInterval(yesterday, tomorrow))
      .toOption
      .get
    val futureBefore = planned.plan.get.daysWithPlans(tomorrow)
      .intervals
      .collectFirst {
        case scheduler.MissionInterval(plannedTask: Task, interval)
            if plannedTask.task.id == futureTask.task.id =>
          interval
      }
      .get

    val tooMuchProgress = planned
      .updateTaskProgress("Future task", Duration(2, "hours"))
    assert(tooMuchProgress.isRight)

    val progressed = planned
      .updateTaskProgress("Future task", Duration(1, "hours"))
      .toOption
      .get
    val rebuilt = progressed.rebuildPlan.toOption.get
    val futureAfter = rebuilt.plan.get.daysWithPlans(tomorrow)
      .intervals
      .collectFirst {
        case scheduler.MissionInterval(plannedTask: Task, interval)
            if plannedTask.task.id == futureTask.task.id =>
          interval
      }
      .get

    assert(futureAfter == futureBefore)

  test("deletes a mission by name"):
    val state = AppState(config).addMission(task)

    val result = state.removeMission("Study")

    assert(result.isRight)
    assert(result.toOption.get.missions.isEmpty)

  test("returns an error when deleting an unknown mission"):
    val result = AppState(config).removeMission("Unknown")

    assert(result.isLeft)

  test("renames a mission"):
    val state = AppState(config).addMission(task)

    val result = state.renameMission("Study", "Math")

    assert(result.isRight)
    assert(result.toOption.get.missions.head.asInstanceOf[Task].task.name == "Math")

  test("does not rename a mission to an existing name"):
    val first = task
    val second = task.copy(task = task.task.copy(name = "Other"))
    val state = AppState(config).addMission(first).addMission(second)

    val result = state.renameMission("Study", "Other")

    assert(result.isLeft)

  test("rejects duplicate mission names when adding missions"):
    val first = task
    val duplicateTask = task.copy(
      task = task.task.copy(id = UUID.randomUUID(), name = "study")
    )
    val duplicateBusy = Busy(
      SimpleMission(UUID.randomUUID(), "STUDY", "Busy"),
      DateInterval(LocalDate.parse("2026-09-01")),
      TimeInterval(LocalTime.of(10, 0), LocalTime.of(11, 0))
    )
    val state = AppState(config).addMission(first)

    assert(state.addMissionChecked(duplicateTask).isLeft)
    assert(state.addMissionChecked(duplicateBusy).isLeft)
    assert(state.addMission(duplicateTask).missions.size == 1)

  test("edits task duration"):
    val state = AppState(config).addMission(task)

    val result = state.editTaskDuration("Study", Duration(3, "hours"))

    assert(result.isRight)
    assert(result.toOption.get.missions.head.asInstanceOf[Task].duration == Duration(3, "hours"))

  test("does not reduce task duration below completed time"):
    val state = AppState(config)
      .addMission(task)
      .buildPlan(DateInterval(
        LocalDate.parse("2026-09-01"),
        LocalDate.parse("2026-09-03")
      ))
      .toOption
      .get
      .updateTaskProgress("Study", Duration(1, "hours"))
      .toOption
      .get

    val result = state.editTaskDuration("Study", Duration(30, "minutes"))

    assert(result.isLeft)

  test("edits routine disabled state"):
    val routine = DefaultRoutines.create(config).head
    val result = AppState(config)
      .addMission(routine)
      .editRoutineDisabled("Sleep", true)

    assert(result.isRight)
    assert(
      result.toOption.get.missions.head
        .asInstanceOf[dto.routine.Routine]
        .temporarilyDisabled
    )

  test("edits routine days using the shared Russian weekday parser"):
    val routine = DefaultRoutines.create(config).head
    val state = AppState(config).addMission(routine)
    val result = RoutineCommandHandler.edit(
      state,
      List(
        "edit-routine",
        routine.task.name,
        "--days",
        "ПН,СР",
        "--start-date",
        "2026-09-01",
        "--end-date",
        "2026-09-30"
      )
    )

    assert(result.isRight)
    assert(
      result.toOption.get.state.missions.head
        .asInstanceOf[Routine]
        .daysOfWeek == Set(DayOfWeek.MONDAY, DayOfWeek.WEDNESDAY)
    )

  test("edits busy interval time"):
    val busy = Busy(
      SimpleMission(UUID.randomUUID(), "Meeting", ""),
      DateInterval(LocalDate.parse("2026-09-01")),
      TimeInterval(LocalTime.of(10, 0), LocalTime.of(11, 0))
    )
    val result = AppState(config)
      .addMission(busy)
      .editBusyTime("Meeting", LocalTime.of(12, 0), LocalTime.of(13, 0))

    assert(result.isRight)
    assert(
      result.toOption.get.missions.head
        .asInstanceOf[Busy]
        .concreteTime.startTime == LocalTime.of(12, 0)
    )

  test("edits task priority and deadline"):
    val state = AppState(config).addMission(task)
    val priorityResult = state.editTaskPriority("Study", dto.MissionPriority.critical)
    val deadlineResult = priorityResult.toOption.get.editTaskEndDate(
      "Study",
      LocalDate.parse("2026-09-05")
    )

    val edited = deadlineResult.toOption.get.missions.head.asInstanceOf[Task]
    assert(edited.priority == dto.MissionPriority.critical)
    assert(edited.date.endDate == LocalDate.parse("2026-09-05"))

  test("saves and loads application state as JSON"):
    val state = AppState(config)
      .addMission(task)
      .buildPlan(DateInterval(
        LocalDate.parse("2026-09-01"),
        LocalDate.parse("2026-09-03")
      ))
      .toOption
      .get
      .updateTaskProgress("Study", Duration(30, "minutes"))
      .toOption
      .get
      .addWarning("saved warning")

    val file = Files.createTempFile("tasktracker-state-", ".json")

    try
      assert(StateStorage.save(state, file.toString).isRight)

      val loaded = StateStorage.load(file.toString, config)

      assert(loaded.isRight)
      assert(loaded.toOption.get.missions.size == 1)
      assert(loaded.toOption.get.planningPeriod.nonEmpty)
      assert(loaded.toOption.get.plan.nonEmpty)
      assert(loaded.toOption.get.warnings.contains("saved warning"))
      assert(loaded.toOption.get.progressHistory.size == 1)
    finally
      Files.deleteIfExists(file)

  test("creates a report with task information"):
    val state = AppState(config)
      .addMission(task)
      .buildPlan(DateInterval(
        LocalDate.parse("2026-09-01"),
        LocalDate.parse("2026-09-03")
      ))
      .toOption
      .get
      .addWarning("report warning")

    val report = ReportGenerator.create(state)

    assert(report.contains("Tasks: 1"))
    assert(report.contains("Total task duration: 2h"))
    assert(report.contains("Remaining duration: 2h"))
    assert(report.contains("Available time in period:"))
    assert(report.contains("Available time in period: 1080m"))
    assert(report.contains("Distribution by day:"))
    assert(report.contains("Study"))
    assert(report.contains("2026-09-01: tasks 120m"))
    assert(report.contains("Applied constraints:"))
    assert(report.contains("Tasks and progress:"))
    assert(report.contains("Warnings:"))
    assert(report.contains("report warning"))
    assert(report.contains("Fully placed tasks: 1"))
    assert(report.contains("Partially placed tasks: 0"))
    assert(report.contains("Total deficit: 0m"))
    assert(report.contains("Maximum load days:"))
    assert(report.contains("Unplaced tasks:"))

  test("reports task deficit by deadline"):
    val deadline = LocalDate.now().plusDays(1)
    val limitedConfig = config.copy(
      planning = config.planning.copy(
        maximumTaskHoursPerDay = 1,
        dailyReserveMinutes = 0,
        deadlineReserveDays = 0
      )
    )
    val result = AppState(limitedConfig)
      .addMission(task.copy(
        date = DateInterval(deadline, deadline)
      ))
      .buildPlan(DateInterval(deadline, deadline))
      .toOption
      .get

    val report = ReportGenerator.create(result)

    assert(report.contains("Deadline deficits:"))
    assert(report.contains(s"До $deadline дефицит: 1h"))

  test("rejects an unknown planning mode in JSON configuration"):
    val file = Files.createTempFile("tasktracker-config-", ".json")
    val json =
      """
        {
          "logFile": "planner.log",
          "stateFile": "planner-state.json",
          "reportDirectory": "reports",
          "defaultPlanningMode": "unknown",
          "planning": {
            "dayStart": "07:00",
            "dayEnd": "23:30",
            "maximumTaskHoursPerDay": 6,
            "minimumTaskBlockMinutes": 30,
            "maximumTaskBlockMinutes": 180,
            "breakAfterMinutes": 120,
            "breakDurationMinutes": 20,
            "dailyReserveMinutes": 60,
            "deadlineReserveDays": 1
          },
          "priorities": {
            "low": 10
          }
        }
      """

    try
      Files.writeString(file, json, StandardCharsets.UTF_8)
      assert(AppConfig.loadJson(file.toString()).isLeft)
    finally
      Files.deleteIfExists(file)

  test("writes application events to a log file"):
    val file = Files.createTempFile("tasktracker-log-", ".log")

    try
      AppLogger.log(file.toString, "Test event")
      val text = Files.readString(file, StandardCharsets.UTF_8)
      assert(text.contains("Test event"))
    finally
      Files.deleteIfExists(file)

  test("rejects a minimum block larger than the daily limit"):
    val invalidConfig = config.planning.copy(
      maximumTaskHoursPerDay = 1,
      minimumTaskBlockMinutes = 90
    )

    assert(OneDayConfig.validateConfig(invalidConfig).isLeft)

  test("does not place a task into a fully busy day"):
    val busy = Busy(
      SimpleMission(UUID.randomUUID(), "Full day", ""),
      DateInterval(LocalDate.parse("2026-09-01")),
      TimeInterval(LocalTime.of(7, 0), LocalTime.of(23, 30))
    )
    val state = AppState(config)
      .addMission(busy)
      .addMission(task)

    val result = state.buildPlan(
      DateInterval(
        LocalDate.parse("2026-09-01"),
        LocalDate.parse("2026-09-01")
      )
    )

    assert(result.isRight)
    assert(
      !result.toOption.get.plan.get.daysWithPlans.values
        .flatMap(_.intervals)
        .exists(_.mission.isInstanceOf[Task])
    )

  test("warns when a new busy interval conflicts with the current plan"):
    val plannedState = AppState(config)
      .addMission(task)
      .buildPlan(DateInterval(
        LocalDate.parse("2026-09-01"),
        LocalDate.parse("2026-09-01")
      ))
      .toOption
      .get
    val busy = Busy(
      SimpleMission(UUID.randomUUID(), "New meeting", ""),
      DateInterval(LocalDate.parse("2026-09-01")),
      TimeInterval(LocalTime.of(7, 0), LocalTime.of(8, 0))
    )

    val updatedState = plannedState.addMission(busy)

    assert(updatedState.plan.nonEmpty)
    assert(updatedState.warnings.exists(_.contains("Rebuild is required")))

  test("warns when moving a busy interval conflicts with the current plan"):
    val busy = Busy(
      SimpleMission(UUID.randomUUID(), "Movable meeting", ""),
      DateInterval(LocalDate.parse("2026-09-02")),
      TimeInterval(LocalTime.of(7, 0), LocalTime.of(8, 0))
    )
    val plannedState = AppState(config)
      .addMission(task)
      .addMission(busy)
      .buildPlan(DateInterval(
        LocalDate.parse("2026-09-01"),
        LocalDate.parse("2026-09-02")
      ))
      .toOption
      .get

    val updatedState = plannedState.editBusyDate(
      "Movable meeting",
      LocalDate.parse("2026-09-01")
    ).toOption.get

    assert(updatedState.plan.nonEmpty)
    assert(updatedState.warnings.exists(_.contains("Rebuild is required")))

  test("marks a task as not placed when there is not enough time"):
    val limitedConfig = config.copy(
      planning = config.planning.copy(
        maximumTaskHoursPerDay = 1,
        dailyReserveMinutes = 0
      )
    )
    val futureDay = LocalDate.now().plusDays(1)
    val limitedTask = task.copy(
      date = DateInterval(futureDay, futureDay)
    )
    val result = AppState(limitedConfig)
      .addMission(limitedTask)
      .buildPlan(DateInterval(
        futureDay,
        futureDay
      ))

    val plannedTask = result.toOption.get.missions.head.asInstanceOf[Task]

    assert(plannedTask.taskState == TaskState.DisplacementError)

  test("rejects an invalid planning period"):
    val invalidPeriod = DateInterval(
      LocalDate.parse("2026-09-05"),
      LocalDate.parse("2026-09-01")
    )

    assert(AppState(config).buildPlan(invalidPeriod).isLeft)

  test("adds default routines only once"):
    val state = AppState(config).addDefaultRoutines

    assert(state.missions.size == 3)
    assert(
      state.missions.collect { case routine: dto.routine.Routine => routine }
        .exists(_.task.name == "Sleep")
    )
    assert(state.addDefaultRoutines.missions.size == 3)
