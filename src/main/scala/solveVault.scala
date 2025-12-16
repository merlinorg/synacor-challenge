package org.merlin.synacor

import scala.collection.immutable.Queue

@main def solveVault(): Unit =
  val (start, end) = ((0, 3), (3, 0))
  val grid         = Vector[Vector[Int | String]](
    Vector("*", 8, "-", 1),
    Vector(4, "*", 11, "*"),
    Vector("+", 4, "-", 18),
    Vector(22, "-", 9, "*")
  )
  println:
    Iterator
      .iterate(Queue((start, 22, "+", Vector.empty[String]))):
        case ((x, y), priorValue, priorOp, path) @: rest =>
          rest.enqueueAll:
            Vector((x - 1, y), (x + 1, y), (x, y - 1), (x, y + 1))
              .zip(Vector("go west", "go east", "go north", "go south"))
              .filter:
                case ((nx, ny), _) =>
                  nx >= 0 && ny >= 0 && nx < 4 && ny < 4 && ((nx, ny) != start) && ((x, y) != end)
              .map:
                case ((x, y), dir) =>
                  (priorOp, grid(y)(x)) match
                    case (_, op: String)   => ((x, y), priorValue, op, path :+ dir)
                    case ("*", value: Int) => ((x, y), priorValue * value, priorOp, path :+ dir)
                    case ("+", value: Int) => ((x, y), priorValue + value, priorOp, path :+ dir)
                    case ("-", value: Int) => ((x, y), priorValue - value, priorOp, path :+ dir)
                    case _                 => ???
        case _                                            => ???
      .collect:
        case (pos, 30, _, path) @: _ if pos == end => path.mkString("\n")
      .next()

object `@:`:
  def unapply[A](v: Queue[A]): Option[(A, Queue[A])] =
    v.dequeueOption
