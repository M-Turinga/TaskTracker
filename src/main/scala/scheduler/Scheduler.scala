package scheduler

import dto.busy.Busy
import dto.datetime.DateInterval
import dto.routine.Routine
import config.OneDayConfig
import scheduler.planners.{FixedMissionPlanner, ReservePlanner}

import java.time.LocalDate

object Scheduler:
  def validate(container: DaysContainer): Either[String, Unit] =
    PlanValidator.validate(container)

  def validate(
                container: DaysContainer,
                planningPeriod: DateInterval,
                config: OneDayConfig,
                missions: Missions
              ): Either[String, Unit] =
    PlanValidator.validate(container, planningPeriod, config, missions)

  def schedule(
                missions: Missions,
                reservedDays: Option[DaysContainer]
              ): DaysContainer = {
    val dates = missions
      .map(_.date)
      .filter(date => date.startDate != LocalDate.MIN && date.endDate != LocalDate.MAX)

    if dates.isEmpty then
      reservedDays.getOrElse(DaysContainer(Map.empty))
    else
      val start = dates.map(_.startDate).min
      val end = dates.map(_.endDate).max
      schedule(missions, DateInterval(start, end), SchedulerDefaults.config, reservedDays)
  }

  def schedule(
                missions: Missions,
                planningPeriod: DateInterval,
                config: OneDayConfig,
                 reservedDays: Option[DaysContainer],
                 planningMode: String = "early",
                 preservedPlan: Option[DaysContainer] = None,
                  priorities: Map[String, Int] = SchedulerDefaults.priorityRanks
               ): DaysContainer = {
    val days = ScheduleOperations.mergePreserved(
      ScheduleOperations.createDays(planningPeriod, reservedDays),
      preservedPlan
    )

    val busies = SchedulerUtils.getBusies(missions)
    val busyPlanned = planBusies(days, busies)

    val routines = SchedulerUtils.getRoutines(missions)
    val routinesPlanned = planRoutines(busyPlanned, routines, config)
    val reservesPlanned = ReservePlanner.addReserves(routinesPlanned, config)

    val tasks = SchedulerUtils.getTasks(missions)
    val result = planTasks(
      reservesPlanned,
      tasks,
      config,
      planningMode,
      priorities
    )
    result
  }

  def planTasks(
                  container: DaysContainer,
                  missions: Missions
                ): DaysContainer =
    TaskPlanner.planTasks(container, missions)

  def planTasks(
                  container: DaysContainer,
                  missions: Missions,
                  config: OneDayConfig
                ): DaysContainer =
    TaskPlanner.planTasks(container, missions, config)

  def planTasks(
                  container: DaysContainer,
                  missions: Missions,
                  config: OneDayConfig,
                  planningMode: String,
                  priorities: Map[String, Int] = SchedulerDefaults.priorityRanks
                ): DaysContainer =
    TaskPlanner.planTasks(container, missions, config, planningMode, priorities)

  def planBusies(
                  alreadyPlanned: DaysContainer,
                  busies: Seq[Busy]
                ): DaysContainer =
    FixedMissionPlanner.planBusies(alreadyPlanned, busies)

  def planRoutines(
                    alreadyPlanned: DaysContainer,
                    routines: Seq[Routine]
                  ): DaysContainer =
    FixedMissionPlanner.planRoutines(alreadyPlanned, routines)

  def planRoutines(
                   alreadyPlanned: DaysContainer,
                   routines: Seq[Routine],
                   config: OneDayConfig
                 ): DaysContainer =
    FixedMissionPlanner.planRoutines(alreadyPlanned, routines, config)
