package app.processors

import scala.annotation.tailrec

object ProcessUtils:

  def process[A](
                  inputStr: String,
                  possibleFlags: Set[String],
                  f: Map[String, String] => Either[String, A]
                ): Either[String, A] =
    parseArgs(
      inputStr.trim.split("\\s+").toList,
      possibleFlags
    ).flatMap(f)


  /**
   * @param args заранее разбитая на слова входная строка
   * @param possibleFlags возможные флаги в строке, см. реализации
   * @return либо сообщение об ошибке, 
   *         либо ключ-значение для всех встреченных аргументов
   */
  def parseArgs(
                         args: List[String],
                         possibleFlags: Set[String]
                       ): Either[String, Map[String, String]] =

    // рекурсия на перевод "-p задание -d выходной"
    // в мапу с ключом == флагу из сета, и их значениями
    @tailrec
    def loop(
              rest: List[String],
              result: Map[String, String]
            ): Either[String, Map[String, String]] = {
      if rest.isEmpty then Right(result)
      else
        // получаем head + остаток List
        val (flag, tail) = (rest.head, rest.tail)
        // если в Set не имеется такого ключа
        if !possibleFlags.contains(flag) then
          Left(s"Unknown flag: $flag")
        else
          // Получили ключ - получаем значение
          // span получит все слова далее, пока не
          // будет найден следующий флаг в строке
          val (value, remaining) =
            tail.span(arg => !possibleFlags.contains(arg))

          if value.isEmpty then
            Left(s"Missing value for $flag")
          else {
            // отдать строку, начинающуюся с флага + map put
            loop(remaining, result + (flag -> value.mkString(" ")))
          }
    }

    loop(args, Map.empty)


