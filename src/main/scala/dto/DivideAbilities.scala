package dto

import scala.concurrent.duration.FiniteDuration



/**
 * Настройки того, можно ли делить дело на части.
 *
 * @param divisible можно ли размещать дело в нескольких блоках
 * @param minBlockHours минимальная длительность одного блока
 */
case class DivideAbilities(
                            divisible: Boolean,
                            minBlockHours: FiniteDuration
                          )
