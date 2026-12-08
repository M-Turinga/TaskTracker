package config

import org.scalatest.funsuite.AnyFunSuite

import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.time.DayOfWeek

class AppConfigTest extends AnyFunSuite:

  private def load(days: String): Either[String, AppConfig] =
    val json =
      s"""
         |{
         |  "planning": {
         |    "dayStart": "07:00",
         |    "dayEnd": "23:30",
         |    "maximumTaskHoursPerDay": 8,
         |    "minimumTaskBlockMinutes": 30,
         |    "maximumTaskBlockMinutes": 180,
         |    "breakAfterMinutes": 120,
         |    "breakDurationMinutes": 10,
         |    "dailyReserveMinutes": 0,
         |    "deadlineReserveDays": 0
         |  },
         |  "defaultPlanningMode": "early",
         |  "logFile": "planner.log",
         |  "stateFile": "planner-state.json",
         |  "reportDirectory": "reports",
         |  "priorities": {"low": 1, "normal": 2},
         |  "defaultRoutines": [
         |    {
         |      "name": "Morning",
         |      "description": "",
         |      "days": $days,
         |      "durationMinutes": 30,
         |      "minBlockMinutes": 10
         |    }
         |  ]
         |}
         |""".stripMargin
    val file = Files.createTempFile("app-config-", ".json")
    try
      Files.writeString(file, json, StandardCharsets.UTF_8)
      AppConfig.loadJson(file.toString)
    finally
      Files.deleteIfExists(file)

  test("accepts weekday names in default routine configuration"):
    val result = load("""["monday", "tuesday"]""")

    assert(
      result.map(_.defaultRoutines.head.daysOfWeek) ==
        Right(Set(DayOfWeek.MONDAY, DayOfWeek.TUESDAY))
    )

  test("keeps accepting numeric weekday values"):
    val result = load("[1, 2]")

    assert(
      result.map(_.defaultRoutines.head.daysOfWeek) ==
        Right(Set(DayOfWeek.MONDAY, DayOfWeek.TUESDAY))
    )
