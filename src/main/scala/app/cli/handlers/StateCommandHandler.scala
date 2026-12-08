package app.cli.handlers

import app.cli.{CliCommandResult, CliOutput}
import app.{AppState, StateStorage}
import config.AppConfig

object StateCommandHandler:
  def handles(command: String): Boolean =
    Set("defaults", "edit", "delete", "reload", "save", "load", "help", "tasks", "unplaced", "overloaded").contains(command)

  def handle(state: AppState, parts: List[String]): Either[String, CliCommandResult] =
    parts match
      case _ :: Nil if parts.head == "defaults" =>
        Right(CliCommandResult(state.addDefaultRoutines, Some("Default routines added"), Some("Default routines added")))
      case _ :: oldName :: "--name" :: newName :: Nil if parts.head == "edit" =>
        state.renameMission(oldName, newName).map(result(_, s"Mission renamed: $oldName -> $newName", s"Mission renamed: $oldName -> $newName"))
      case _ :: name :: Nil if parts.head == "delete" =>
        state.removeMission(name).map(result(_, s"Mission deleted: $name", s"Mission deleted: $name"))
      case _ :: Nil if parts.head == "reload" =>
        AppConfig.loadDefault.map(config => CliCommandResult(state.copy(config = config), Some("Configuration reloaded"), Some("Configuration reloaded and validated"), state.plan.nonEmpty))
      case _ :: Nil if parts.head == "save" =>
        StateStorage.save(state, state.config.stateFile).map(_ => CliCommandResult(state, Some(s"State saved to ${state.config.stateFile}"), Some("State saved successfully")))
      case _ :: Nil if parts.head == "load" =>
        StateStorage.load(state.config.stateFile, state.config).map(updated => CliCommandResult(updated, Some(s"State loaded from ${state.config.stateFile}"), Some("State loaded successfully")))
      case _ :: Nil if parts.head == "help" =>
        CliOutput.showHelp(); Right(CliCommandResult(state))
      case _ :: Nil if parts.head == "tasks" =>
        CliOutput.showTasks(state); Right(CliCommandResult(state))
      case _ :: Nil if parts.head == "unplaced" =>
        CliOutput.showUnplaced(state); Right(CliCommandResult(state))
      case _ :: Nil if parts.head == "overloaded" =>
        CliOutput.showOverloaded(state); Right(CliCommandResult(state))
      case _ if parts.head == "edit" => Left("Usage: edit OLD_NAME --name NEW_NAME")
      case _ if parts.head == "delete" => Left("Usage: delete NAME")
      case _ => Left("Invalid command format")

  private def result(state: AppState, message: String, log: String): CliCommandResult =
    CliCommandResult(state, Some(message), Some(log))
