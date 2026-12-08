package app.cli

import app.AppState

final case class CliCommandResult(
                                   state: AppState,
                                   message: Option[String] = None,
                                   logMessage: Option[String] = None,
                                   rebuildRequired: Boolean = false
                                 )
