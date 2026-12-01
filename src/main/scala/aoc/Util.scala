package aoc.util

import scala.util.Using

def input(year: Int, day: Int): List[String] =
  val pad = f"$day%02d"
  Using.resource(io.Source.fromResource(s"$year/day-$pad.txt")) { source =>
    source.getLines.toList
  }

def example(year: Int, day: Int): List[String] =
  val pad = f"$day%02d"
  Using.resource(io.Source.fromResource(s"$year/day-$pad-ex.txt")) { source =>
    source.getLines.toList
  }
