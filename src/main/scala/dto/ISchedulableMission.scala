package dto

import dto.datetime.DateInterval

trait ISchedulableMission:
  def task: SimpleMission
  def priority: MissionPriority
  def date: DateInterval

  final def id: java.util.UUID = task.id
  final def name: String = task.name
