package dto.datetime

import java.time.LocalDate

case class DateInterval(
                          startDate: LocalDate, 
                          endDate: LocalDate,
                        ):
  def this(date: LocalDate) = this(date, date)

  def contains(date: LocalDate): Boolean =
    !date.isBefore(startDate) && !date.isAfter(endDate)

  def isValid: Boolean =
    !endDate.isBefore(startDate)

object DateInterval:
  def apply(date: LocalDate): DateInterval =
    new DateInterval(date, date)
