package presentation

import dto.datetime.TimeInterval

import java.time.LocalDate

final case class DayTimeReport(
                                day: LocalDate,
                                dayMinutes: Int,
                                busyMinutes: Int,
                                reserveMinutes: Int,
                                maximumTaskMinutes: Int,
                                availableForTasksMinutes: Int,
                                freeIntervals: List[TimeInterval]
                              )