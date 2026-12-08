package scheduler

import dto.busy.Busy
import dto.routine.Routine
import dto.task.Task

object SchedulerUtils:
  def getRoutines(missions: Missions): Seq[Routine] =
    missions.collect { case r: Routine => r }

  def getBusies(missions: Missions): Seq[Busy] =
    missions.collect { case b: Busy => b }

  def getTasks(missions: Missions): Seq[Task] =
    missions.collect { case t: Task => t }
  
  
