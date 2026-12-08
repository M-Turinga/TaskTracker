package app.processors

import org.scalatest.funsuite.AnyFunSuite
import dto.MissionPriority
import dto.datetime.DateInterval
import dto.task.{Task, TaskState}

import java.time.LocalDate
import scala.concurrent.duration.Duration

class TaskProcessorTest extends AnyFunSuite:

  private val processor = new TaskProcessor

  private val validArgs =
    "-n Учёба -p high -s 2026-10-20 -e 2026-10-25 --dur 2h --block 30m"

  test("creates task with valid arguments"):
    val result = processor.process(validArgs)

    assert(result.isRight)

  test("creates task with correct field values"):
    val result = processor.process(
      "-n Учёба -p high -s 2026-10-20 -e 2026-10-25 --dur 2h --block 30m --desc Подготовка к экзамену"
    )

    assert(result.isRight)

    val task = result.toOption.get.asInstanceOf[Task]

    assert(task.task.name == "Учёба")
    assert(task.task.description == "Подготовка к экзамену")
    assert(task.priority == MissionPriority.high)
    assert(task.taskState == TaskState.Planned)

    assert(
      task.date == DateInterval(
        LocalDate.parse("2026-10-20"),
        LocalDate.parse("2026-10-25")
      )
    )

    assert(task.duration == Duration(2, "hours"))
    assert(task.timeSpent == Duration.Zero)
    assert(task.divideAbilities.divisible)

  test("uses empty description when --desc is absent"):
    val result = processor.process(validArgs)

    val task = result.toOption.get.asInstanceOf[Task]

    assert(task.task.description == "")

  test("returns error when name is missing"):
    val result = processor.process(
      "-p high -s 2026-10-20 -e 2026-10-25 --dur 2h --block 30m"
    )

    assert(result.isLeft)

  test("returns error when priority is missing"):
    val result = processor.process(
      "-n Учёба -s 2026-10-20 -e 2026-10-25 --dur 2h --block 30m"
    )

    assert(result.isLeft)

  test("returns error for invalid priority"):
    val result = processor.process(
      "-n Учёба -p impossible -s 2026-10-20 -e 2026-10-25 --dur 2h --block 30m"
    )

    assert(result.isLeft)

  test("returns error when start date is invalid"):
    val result = processor.process(
      "-n Учёба -p high -s abc -e 2026-10-25 --dur 2h --block 30m"
    )

    assert(result.isLeft)

  test("returns error when end date is missing"):
    val result = processor.process(
      "-n Учёба -p high -s 2026-10-20 --dur 2h --block 30m"
    )

    assert(result.isLeft)

  test("returns error when duration is invalid"):
    val result = processor.process(
      "-n Учёба -p high -s 2026-10-20 -e 2026-10-25 --dur abc --block 30m"
    )

    assert(result.isLeft)

  test("returns error when block duration is invalid"):
    val result = processor.process(
      "-n Учёба -p high -s 2026-10-20 -e 2026-10-25 --dur 2h --block abc"
    )

    assert(result.isLeft)

  test("creates an indivisible task when block is missing"):
    val result = processor.process(
      "-n Учёба -p high -s 2026-10-20 -e 2026-10-25 --dur 2h"
    )

    assert(result.isRight)
    assert(!result.toOption.get.asInstanceOf[Task].divideAbilities.divisible)

  test("returns error for unknown flag"):
    val result = processor.process(
      "-n Учёба -p high -s 2026-10-20 -e 2026-10-25 --dur 2h --block 30m --unknown x"
    )

    assert(result.isLeft)
