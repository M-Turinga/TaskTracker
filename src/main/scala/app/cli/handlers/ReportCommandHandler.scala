package app.cli.handlers

import app.cli.CliCommandResult
import app.{AppState, ReportGenerator}

object ReportCommandHandler:
  def handles(command: String): Boolean = command == "report"

  def handle(state: AppState, parts: List[String]): Either[String, CliCommandResult] =
    if parts == List("report") then
      println(ReportGenerator.create(state))
      ReportGenerator.save(state).map(path =>
        CliCommandResult(state, Some(s"Report saved to $path"), Some(s"Report created successfully: $path"))
      )
    else
      Left("Usage: report")
