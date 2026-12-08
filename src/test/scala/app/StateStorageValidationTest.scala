package app

import config.{AppConfig, OneDayConfig}
import org.scalatest.funsuite.AnyFunSuite

import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.time.LocalTime

class StateStorageValidationTest extends AnyFunSuite:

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
      0
    ),
    "early",
    "planner.log",
    "planner-state.json",
    "reports",
    Map("low" -> 10, "normal" -> 20, "high" -> 30, "critical" -> 40)
  )

  private def stateJson(
                        duration: Long = 120,
                        timeSpent: Long = 0,
                        state: String = "Planned",
                        startDate: String = "2026-09-01",
                        endDate: String = "2026-09-03",
                        divisible: Boolean = true,
                        minBlock: Long = 30,
                        busyStart: String = "10:00",
                        busyEnd: String = "11:00",
                        includeBusy: Boolean = false,
                        historyCompletedMinutes: Option[Long] = None,
                        planningPeriodJson: String = "null",
                        planJson: String = "null"
                      ): String =
    val busy =
      if includeBusy then
        s"""
           |,
           |    {
           |      "type": "busy",
           |      "mission": {
           |        "id": "00000000-0000-0000-0000-000000000002",
           |        "name": "Meeting",
           |        "description": "",
           |        "createdAt": "2026-01-01T10:00:00"
           |      },
           |      "date": {
           |        "start": "2026-09-01",
           |        "end": "2026-09-01"
           |      },
           |      "start": "$busyStart",
           |      "end": "$busyEnd"
           |    }
           |""".stripMargin
      else
        ""
    val history =
      historyCompletedMinutes match
        case Some(minutes) =>
          s"""
             |    {
             |      "taskId": "00000000-0000-0000-0000-000000000001",
             |      "taskName": "Task",
             |      "addedMinutes": $minutes,
             |      "createdAt": "2026-01-01T10:00:00",
             |      "date": "2026-09-01",
             |      "startTime": "10:00",
             |      "endTime": "11:00",
             |      "completedMinutes": $minutes
             |    }
             |""".stripMargin
        case None =>
          ""

    s"""
       |{
       |  "missions": [
       |    {
       |      "type": "task",
       |      "mission": {
       |        "id": "00000000-0000-0000-0000-000000000001",
       |        "name": "Task",
       |        "description": "",
       |        "createdAt": "2026-01-01T10:00:00"
       |      },
       |      "priority": "normal",
       |      "state": "$state",
       |      "date": {
       |        "start": "$startDate",
       |        "end": "$endDate"
       |      },
       |      "durationMinutes": $duration,
       |      "timeSpentMinutes": $timeSpent,
       |      "divisible": $divisible,
       |      "minBlockMinutes": $minBlock,
       |      "useReserve": false
       |    }$busy
       |  ],
       |  "planningPeriod": $planningPeriodJson,
       |  "unavailableDays": [],
       |  "warnings": [],
       |  "plan": $planJson,
       |  "progressHistory": [$history
       |  ]
       |}
       |""".stripMargin

  private def loadJson(json: String): Either[String, AppState] =
    val file = Files.createTempFile("invalid-state-", ".json")
    try
      Files.writeString(file, json, StandardCharsets.UTF_8)
      StateStorage.load(file.toString, config)
    finally
      Files.deleteIfExists(file)

  test("rejects a non-positive task duration"):
    assert(loadJson(stateJson(duration = 0)).isLeft)

  test("rejects completed time greater than task duration"):
    assert(loadJson(stateJson(duration = 60, timeSpent = 120)).isLeft)

  test("rejects a minimum block greater than remaining time for an indivisible task"):
    assert(
      loadJson(
        stateJson(
          duration = 120,
          timeSpent = 90,
          divisible = false,
          minBlock = 60
        )
      ).isLeft
    )

  test("rejects a reversed task date interval"):
    assert(
      loadJson(
        stateJson(
          startDate = "2026-09-03",
          endDate = "2026-09-01"
        )
      ).isLeft
    )

  test("rejects a task status that does not match progress"):
    assert(
      loadJson(
        stateJson(
          timeSpent = 60,
          state = "Planned"
        )
      ).isLeft
    )

  test("rejects an expired task with a non-expired status"):
    assert(
      loadJson(
        stateJson(
          startDate = "2020-08-01",
          endDate = "2020-09-01"
        )
      ).isLeft
    )

  test("rejects a busy interval crossing midnight without permission"):
    assert(
      loadJson(
        stateJson(
          includeBusy = true,
          busyStart = "23:00",
          busyEnd = "07:00"
        )
      ).isLeft
    )

  test("rejects progress history exceeding time spent"):
    assert(
      loadJson(
        stateJson(
          duration = 360,
          timeSpent = 120,
          state = "InProgress",
          historyCompletedMinutes = Some(300)
        )
      ).isLeft
    )

  test("rejects a busy interval placed on a different day"):
    val plan =
      """
        |{
        |  "days": [
        |    {
        |      "date": "2026-09-02",
        |      "isReserved": false,
        |      "intervals": [
        |        {
        |          "mission": {
        |            "type": "busy",
        |            "mission": {
        |              "id": "00000000-0000-0000-0000-000000000002",
        |              "name": "Meeting",
        |              "description": "",
        |              "createdAt": "2026-01-01T10:00:00"
        |            },
        |            "date": {
        |              "start": "2026-09-01",
        |              "end": "2026-09-01"
        |            },
        |            "start": "10:00",
        |            "end": "11:00",
        |            "allowCrossingMidnight": false
        |          },
        |          "start": "10:00",
        |          "end": "11:00",
        |          "allowCrossingMidnight": false
        |        }
        |      ],
        |      "reserveIntervals": []
        |    }
        |  ],
        |  "reserveWarnings": []
        |}
        |""".stripMargin

    assert(
      loadJson(
        stateJson(
          includeBusy = true,
          planningPeriodJson =
            """{"start":"2026-09-01","end":"2026-09-03"}""",
          planJson = plan
        )
      ).isLeft
    )
