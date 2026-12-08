package app.cli

import app.*
import app.cli.handlers.{BusyCommandHandler, PlanCommandHandler, ReportCommandHandler, StateCommandHandler, TaskCommandHandler}
import app.processors.{BusyProcessor, RoutineProcessor, TaskProcessor}

import scala.annotation.tailrec
import scala.io.StdIn

object CliApplication:
  def run(initialState: AppState): Unit =
    var state = initialState
    val commands = CommandsContainer(Map(
      "task" -> new TaskProcessor().process,
      "busy" -> new BusyProcessor().process,
      "routine" -> new RoutineProcessor().process
    ))

    def askToRebuild(): Unit =
      print("Перестроить план? (yes/no)\n")
      val answer = Option(StdIn.readLine()).map(_.trim.toLowerCase).getOrElse("no")
      if answer == "yes" || answer == "y" then
        state.rebuildPlan match
          case Right(updated) =>
            state = updated
            println("Plan rebuilt")
            AppLogger.log(state.config.logFile, "Plan rebuild completed")
          case Left(error) =>
            state = state.copy(plan = None)
            println(s"Plan was not rebuilt: $error")
            AppLogger.log(state.config.logFile, s"Plan rebuild failed: $error")
      else
        state = state.copy(plan = None)
        println("Plan was not rebuilt")
        AppLogger.log(state.config.logFile, "Plan rebuild declined; current plan cleared")

    def applyResult(result: CliCommandResult, previousWarnings: Int): Unit =
      state = result.state
      result.message.foreach(println)
      result.logMessage.foreach(message => AppLogger.log(state.config.logFile, message))
      val newWarnings = state.warnings.drop(previousWarnings)
      newWarnings.foreach { warning =>
        println(s"Warning: $warning")
        AppLogger.log(state.config.logFile, s"Planning warning: $warning")
      }
      if result.rebuildRequired then askToRebuild()

    def handleInput(input: String): Unit =
      AppLogger.log(state.config.logFile, s"Command: $input")
      val parts = input.split("\\s+").toList
      val command = parts.head
      val previousWarnings = state.warnings.size

      val handled: Option[Either[String, CliCommandResult]] =
        if BusyCommandHandler.handles(command) then
          Some(BusyCommandHandler.handle(state, parts))
        else if TaskCommandHandler.handles(command) then
          Some(TaskCommandHandler.handle(state, parts))
        else if PlanCommandHandler.handles(command) then
          Some(PlanCommandHandler.handle(state, parts))
        else if StateCommandHandler.handles(command) then
          Some(StateCommandHandler.handle(state, parts))
        else if ReportCommandHandler.handles(command) then
          Some(ReportCommandHandler.handle(state, parts))
        else
          None

      handled match
        case Some(Right(result)) =>
          applyResult(result, previousWarnings)
        case Some(Left(error)) =>
          println(s"Error: $error")
          AppLogger.log(state.config.logFile, s"Command failed: $input; $error")
        case None =>
          commands.execute(input) match
            case Left(error) =>
              println(s"Error: $error")
              AppLogger.log(state.config.logFile, s"Command failed: $input; $error")
            case Right(mission) =>
              state.addMissionChecked(mission) match
                case Left(error) =>
                  println(s"Error: $error")
                  AppLogger.log(state.config.logFile, s"Command failed: $input; $error")
                case Right(updated) =>
                  state = updated
                  CliOutput.showMission(mission)
                  println(s"Saved in memory. Missions: ${state.missions.size}")
                  AppLogger.log(state.config.logFile, s"Mission added: ${mission.name}")
                  if state.warnings.size > previousWarnings then
                    println(s"Warning: ${state.warnings.last}")
                    askToRebuild()

    @tailrec
    def loop(): Unit =
      print("> ")
      Option(StdIn.readLine()) match
        case None =>
          AppLogger.log(state.config.logFile, "Application stopped (EOF)")
        case Some(line) if line.trim.equalsIgnoreCase("exit") =>
          AppLogger.log(state.config.logFile, "Application stopped")
        case Some(line) =>
          val input = line.trim
          if input.nonEmpty then handleInput(input)
          loop()

    loop()
