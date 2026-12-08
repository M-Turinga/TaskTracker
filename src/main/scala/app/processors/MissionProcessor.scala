package app.processors

import dto.ISchedulableMission

trait MissionProcessor:
  val possibleFlags: Set[String]

  protected def construct(map: Map[String, String]): Either[String, ISchedulableMission]
  
  def process(inputStr: String): Either[String, ISchedulableMission] = {
    ProcessUtils.process(inputStr, possibleFlags, construct)
  }
