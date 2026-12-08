package app.processors

import org.scalatest.funsuite.AnyFunSuite
import dto.datetime.{DateInterval, MissionTime, TimeInterval}
import dto.routine.Routine

import java.time.{DayOfWeek, LocalDate, LocalTime}
import scala.concurrent.duration.Duration

class RoutineProcessorTest extends AnyFunSuite:

  private val processor = new RoutineProcessor

  private val durationArgs =
    "-n Зарядка --dur 30m --block 10m"

  private val fixedTimeArgs =
    "-n Зарядка -st 07:00 -et 07:30"

  test("creates routine with duration"):
    val result = processor.process(durationArgs)
    assert(result.isRight)

  test("creates routine with fixed time interval"):
    val result = processor.process(fixedTimeArgs)
    assert(result.isRight)

  test("creates routine with correct duration fields"):
    val result = processor.process(
      "-n Зарядка --dur 30m --block 10m --desc Утренняя зарядка --dis on --sd 2026-10-20 --ed 2026-12-31 --weekdays ПН СР ПТ"
    )
    
    println(result)
    assert(result.isRight)


    val routine = result.toOption.get.asInstanceOf[Routine]

    assert(routine.task.name == "Зарядка")
    assert(routine.task.description == "Утренняя зарядка")
    assert(routine.temporarilyDisabled)
    assert(routine.time == MissionTime.Duration(Duration(30, "minutes")))
    assert(routine.date == DateInterval(
      LocalDate.parse("2026-10-20"),
      LocalDate.parse("2026-12-31")
    ))
    assert(routine.daysOfWeek == Set(
      DayOfWeek.MONDAY,
      DayOfWeek.WEDNESDAY,
      DayOfWeek.FRIDAY
    ))

  test("creates routine with correct fixed time fields"):
    val result = processor.process(fixedTimeArgs)

    assert(result.isRight)

    val routine = result.toOption.get.asInstanceOf[Routine]

    assert(routine.time == MissionTime.FixedInterval(
      TimeInterval(LocalTime.parse("07:00"), LocalTime.parse("07:30"))
    ))

  test("creates routine with an allowed window"):
    val result = processor.process(
      "-n Питание --dur 3h --block 30m --from 07:00 --to 22:00"
    )

    assert(result.isRight)
    val routine = result.toOption.get.asInstanceOf[Routine]
    assert(routine.allowedWindow.contains(
      TimeInterval(LocalTime.parse("07:00"), LocalTime.parse("22:00"))
    ))

  test("uses default values when optional arguments are absent"):
    val result = processor.process(durationArgs)

    assert(result.isRight)

    val routine = result.toOption.get.asInstanceOf[Routine]

    assert(!routine.temporarilyDisabled)
    assert(routine.task.description == "")
    assert(routine.date == DateInterval(LocalDate.MIN, LocalDate.MAX))
    assert(routine.daysOfWeek == DayOfWeek.values().toSet)

  test("uses zero block duration when --block is absent"):
    val result = processor.process("-n Зарядка --dur 30m")

    assert(result.isRight)

    val routine = result.toOption.get.asInstanceOf[Routine]
    assert(!routine.divideAbilities.divisible)

  test("returns error when name is missing"):
    val result = processor.process("--dur 30m --block 10m")
    assert(result.isLeft)

  test("returns error when both time options are missing"):
    val result = processor.process("-n Зарядка")
    assert(result.isLeft)

  test("returns error when duration is invalid"):
    val result = processor.process("-n Зарядка --dur abc --block 10m")
    assert(result.isLeft)

  test("returns error when routine duration exceeds one day"):
    val result = processor.process("-n Зарядка --dur 25h --block 1h")
    assert(result.isLeft)

  test("returns error for negative routine duration"):
    val result = processor.process("-n Зарядка --dur -30m --block 10m")
    assert(result.isLeft)

  test("returns error when fixed start time is invalid"):
    val result = processor.process("-n Зарядка -st abc -et 07:30")
    assert(result.isLeft)

  test("returns error when fixed end time is invalid"):
    val result = processor.process("-n Зарядка -st 07:00 -et abc")
    assert(result.isLeft)

  test("returns error when block duration is invalid"):
    val result = processor.process("-n Зарядка --dur 30m --block abc")
    assert(result.isLeft)

  test("returns error when start date is invalid"):
    val result = processor.process(
      "-n Зарядка --dur 30m -sd abc"
    )
    assert(result.isLeft)

  test("returns error when end date is invalid"):
    val result = processor.process(
      "-n Зарядка --dur 30m -ed abc"
    )
    assert(result.isLeft)

  test("returns error for invalid --dis value"):
    val result = processor.process(
      "-n Зарядка --dur 30m --dis maybe"
    )
    assert(result.isLeft)

  test("returns error for invalid weekdays"):
    val result = processor.process(
      "-n Зарядка --dur 30m --weekdays XYZ"
    )
    assert(result.isLeft)

  test("returns error for unknown flag"):
    val result = processor.process(
      "-n Зарядка --dur 30m --unknown value"
    )
    assert(result.isLeft)
