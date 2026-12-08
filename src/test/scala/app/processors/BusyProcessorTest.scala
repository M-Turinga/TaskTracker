package app.processors

import org.scalatest.funsuite.AnyFunSuite
import dto.datetime.{DateInterval, TimeInterval}
import dto.busy.Busy

import java.time.{LocalDate, LocalTime}

class BusyProcessorTest extends AnyFunSuite:

  private val processor = new BusyProcessor

  private val validArgs =
    "-n Встреча -d 2026-10-20 -s 10:00 -e 11:30"

  test("creates busy with valid arguments"):
    val result = processor.process(validArgs)
    assert(result.isRight)

  test("creates busy with correct field values"):
    val result = processor.process(
      "-n Встреча -d 2026-10-20 -s 10:00 -e 11:30 --desc Встреча с преподавателем"
    )

    assert(result.isRight)

    val busy = result.toOption.get.asInstanceOf[Busy]

    assert(busy.task.name == "Встреча")
    assert(busy.task.description == "Встреча с преподавателем")
    assert(busy.date ==  DateInterval(LocalDate.parse("2026-10-20")))
    assert(
      busy.concreteTime == TimeInterval(
        LocalTime.parse("10:00"),
        LocalTime.parse("11:30")
      )
    )

  test("uses empty description when --desc is absent"):
    val result = processor.process(validArgs)

    assert(result.isRight)

    val busy = result.toOption.get.asInstanceOf[Busy]
    assert(busy.task.description == "")

  test("returns error when name is missing"):
    val result = processor.process(
      "-d 2026-10-20 -s 10:00 -e 11:30"
    )
    assert(result.isLeft)

  test("returns error when date is missing"):
    val result = processor.process(
      "-n Встреча -s 10:00 -e 11:30"
    )
    assert(result.isLeft)

  test("returns error when date is invalid"):
    val result = processor.process(
      "-n Встреча -d abc -s 10:00 -e 11:30"
    )
    assert(result.isLeft)

  test("returns error when start time is missing"):
    val result = processor.process(
      "-n Встреча -d 2026-10-20 -e 11:30"
    )
    assert(result.isLeft)

  test("returns error when start time is invalid"):
    val result = processor.process(
      "-n Встреча -d 2026-10-20 -s abc -e 11:30"
    )
    assert(result.isLeft)

  test("returns error when end time is missing"):
    val result = processor.process(
      "-n Встреча -d 2026-10-20 -s 10:00"
    )
    assert(result.isLeft)

  test("returns error when end time is invalid"):
    val result = processor.process(
      "-n Встреча -d 2026-10-20 -s 10:00 -e abc"
    )
    assert(result.isLeft)

  test("returns error for unknown flag"):
    val result = processor.process(
      "-n Встреча -d 2026-10-20 -s 10:00 -e 11:30 --unknown x"
    )
    assert(result.isLeft)

