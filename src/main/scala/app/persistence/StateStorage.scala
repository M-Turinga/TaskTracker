package app

import config.AppConfig
import io.circe.parser.parse

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.util.Try

object StateStorage:
  def save(state: AppState, path: String): Either[String, Unit] =
    Try {
      val file = Path.of(path)
      if file.getParent != null then
        Files.createDirectories(file.getParent)
      Files.writeString(
        file,
        StateJsonCodec.encode(state).spaces2,
        StandardCharsets.UTF_8
      )
      ()
    }.toEither.left.map(error => s"Cannot save state: ${error.getMessage}")

  def load(path: String, config: AppConfig): Either[String, AppState] =
    Try(Files.readString(Path.of(path), StandardCharsets.UTF_8))
      .toEither.left.map(error => s"Cannot load state: ${error.getMessage}")
      .flatMap { text =>
        parse(text)
          .left.map(error => s"Invalid state JSON: ${error.getMessage}")
          .flatMap { json =>
            StateJsonCodec.decode(json, config)
              .flatMap { state =>
                StateValidator.validate(state).map(_ => state)
              }
          }
      }
