package app

import app.cli.CliApplication
import config.AppConfig

object App:
  @main
  def main(): Unit =
    AppConfig.loadDefault match
      case Left(error) =>
        println(s"Configuration error: $error")

      case Right(config) =>
        println(s"Configuration loaded. Planning mode: ${config.defaultPlanningMode}")
        AppLogger.log(config.logFile, "Configuration loaded and validated")
        println("Default routine template is available: defaults")
        AppLogger.log(config.logFile, "Application started")

        val initialState =
          StateStorage.load(config.stateFile, config) match
            case Right(savedState) =>
              println(s"State loaded from ${config.stateFile}")
              AppLogger.log(config.logFile, "State loaded automatically")
              savedState
            case Left(error) =>
              println(
                s"Warning: saved state was not loaded: $error. " +
                  "Starting with an empty state."
              )
              AppState(config)

        CliApplication.run(initialState.refreshTaskStates())
