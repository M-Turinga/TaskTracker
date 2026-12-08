package app

import config.AppConfig
import dto.{DivideAbilities, SimpleMission}
import dto.datetime.{DateInterval, MissionTime, TimeInterval}
import dto.routine.Routine

import java.time.{DayOfWeek, LocalDate, LocalTime}
import java.util.UUID
import scala.concurrent.duration.Duration

object DefaultRoutines:

  private val everyDay = DayOfWeek.values().toSet
  private val forever = DateInterval(LocalDate.MIN, LocalDate.MAX)

  private def createFallback: Seq[Routine] =
    Seq(
      Routine(
        SimpleMission(UUID.randomUUID(), "Sleep", "Default sleep routine"),
        false,
        MissionTime.FixedInterval(
           TimeInterval(
             LocalTime.of(23, 30),
             LocalTime.of(7, 30),
             allowCrossingMidnight = true
           )
        ),
        forever,
        everyDay,
        DivideAbilities(false, Duration.Zero)
      ),
      Routine(
        SimpleMission(UUID.randomUUID(), "Food", "Default food routine"),
        false,
        MissionTime.Duration(Duration(3, "hours")),
        forever,
        everyDay,
        DivideAbilities(true, Duration(30, "minutes"))
      ),
      Routine(
        SimpleMission(UUID.randomUUID(), "Household", "Default household routine"),
        false,
        MissionTime.Duration(Duration(1, "hours")),
        forever,
        everyDay,
        DivideAbilities(true, Duration(30, "minutes"))
      )
    )

  def create(config: AppConfig): Seq[Routine] =
    if config.defaultRoutines.isEmpty then
      createFallback
    else
      config.defaultRoutines.map { routine =>
        val time = (routine.start, routine.end, routine.durationMinutes) match
          case (Some(start), Some(end), _) =>
            MissionTime.FixedInterval(
              TimeInterval(
                start,
                end,
                allowCrossingMidnight = routine.allowCrossingMidnight
              )
            )
          case (_, _, Some(minutes)) =>
            MissionTime.Duration(Duration(minutes, "minutes"))
          case _ =>
            MissionTime.Duration(Duration.Zero)

        Routine(
          SimpleMission(
            UUID.randomUUID(),
            routine.name,
            routine.description
          ),
          false,
          time,
          forever,
          routine.daysOfWeek,
          DivideAbilities(
            routine.durationMinutes.isDefined,
            Duration(routine.minBlockMinutes, "minutes")
          )
        )
      }
