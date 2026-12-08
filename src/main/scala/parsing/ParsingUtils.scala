package parsing

object ParsingUtils:
  def getEitherWrapped(
                        params: Map[String, String],
                        key: String
                      ): Either[String, String] =
    params.get(key).toRight(s"Missing required parameter: $key")
