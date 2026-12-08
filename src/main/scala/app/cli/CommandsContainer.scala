package app

import dto.ISchedulableMission

final case class CommandsContainer(processors: Map[String, String => Either[String, ISchedulableMission]]):
  def execute(input: String): Either[String, ISchedulableMission] =
    val line = input.trim

    if line.isEmpty then
      Left("Empty command")
    else
      val parts = line.split("\\s+", 2)
      val commandName = parts(0).toLowerCase
      val parameters = parts.lift(1).getOrElse("").trim

      processors
        .get(commandName)
        .toRight(s"Unknown command: $commandName")
        .flatMap(process => process(parameters))


