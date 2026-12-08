package dto

 /**
 * Если к low - critical вопросов нет, то далее есть.
 * <ul>
 *  <li> mandatory - вообще никак нельзя пропускать. Если не поставлено 
 *    конкретное время начала/конца, тол обязательно в течение дня
 *  <li> fixed_time - Имеет приоритет равный mandatory,
 *    однако, указывает явно, что время начала/конца явно задано и не сдвигаемо
 * </ul>
 */
enum MissionPriority(val value: String):
  case low extends MissionPriority("low")
  case normal extends MissionPriority("normal")
  case high extends MissionPriority("high")
  case critical extends MissionPriority("critical")
  case mandatory extends MissionPriority("mandatory")
  case fixed_time extends MissionPriority("fixed_time")
  
object MissionPriority:
  def parsePriority(value: String): Either[String, MissionPriority] =
    MissionPriority.values
      .find(_.value == value)
      .toRight(s"Invalid priority: $value")