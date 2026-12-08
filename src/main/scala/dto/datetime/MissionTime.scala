package dto.datetime

import scala.concurrent.duration.FiniteDuration

/**
 * Так как мы имеем при создании задания (Task, Busy, Routine),
 * возможность указать:
 * <ul>
 *  <li> Либо конкретные временные рамки
 *  <li> Либо длительность
 * </ul>
 * То мы имеем дело со стандартным ADT, который у нас
 * складывает два множества - либо это чисто Duration,
 * либо это у нас ConcreteTime
 */
enum MissionTime:
  case FixedInterval(interval: TimeInterval)
  case Duration(duration: FiniteDuration)

//  если Duration задан, то ConcreteTime точно нет
//  из чего следует, что при ConcreteTime isDivided == false
//  а при Duration мы имеем выбор.