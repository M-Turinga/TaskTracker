package app

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, StandardOpenOption}
import java.time.LocalDateTime
object AppLogger:

  def log(path: String, message: String): Unit =
    try
      val file = Path.of(path)
      if file.getParent != null then
        Files.createDirectories(file.getParent)

      val line = s"${LocalDateTime.now()} $message${System.lineSeparator()}"
      Files.writeString(
        file,
        line,
        StandardCharsets.UTF_8,
        StandardOpenOption.CREATE,
        StandardOpenOption.APPEND
      )
    catch
      case error: Exception =>
        System.err.println(
          s"Logging failed for '$path': ${Option(error.getMessage).getOrElse(error.getClass.getSimpleName)}"
        )
    ()
