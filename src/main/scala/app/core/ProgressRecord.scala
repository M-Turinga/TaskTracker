package app

import java.time.LocalDateTime
import java.time.{LocalDate, LocalTime}
import java.util.UUID
import scala.concurrent.duration.FiniteDuration

case class ProgressRecord(
                          taskId: UUID,
                          taskName: String,
                          addedTime: FiniteDuration,
                          createdAt: LocalDateTime,
                          date: LocalDate = LocalDate.MIN,
                          startTime: LocalTime = LocalTime.MIN,
                          endTime: LocalTime = LocalTime.MIN,
                          completedMinutes: Long = 0L
                        )
