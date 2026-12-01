val input = aoc.util.input(2016, 1).head

import aoc.{Point, Dir}

val commands = input.split((", ")).toList

commands foreach println
// small jumps enough to throw into a set

val states = commands.scanLeft((Point.origin, Dir.N)):
  case ((pos, dir), command) =>
    val turn = command.head
    val dist = command.tail.toInt
    val newDir = turn match
      case 'R' => dir.turnRight
      case 'L' => dir.turnLeft
    val newPos = pos.move(newDir, dist)
    newPos -> newDir

val endPos = states.last._1

val ans1 = endPos.dist(Point.origin)

states foreach println

type State = (Point, Dir)

def find(visited: Set[Point], lastPos: Point, toVisit: List[State]): Option[Point] =
  toVisit.headOption.flatMap:
    case (nextPos, _) =>
      val newPoints = aoc.Line(lastPos, nextPos).points.toList.tail
      newPoints.find(visited.contains).orElse:
        find(visited ++ newPoints, nextPos, toVisit.tail)

val visitedTwice = find(Set.empty, Point.origin, states.tail).get

val ans2 = visitedTwice.dist(Point.origin)

//
