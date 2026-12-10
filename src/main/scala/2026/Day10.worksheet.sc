import `2026`.`10`.*

import util.chaining.*
import aoc.Area

val grids: List[Vector[String]] = parse(aoc.util.example(2026, 10))

val costMaps = grids.map: grid =>
  Area(grid).pointsIterator.filter(grid(_) == 'S')
    .toVector.sortBy(_.x)
    .map(costMap(_, grid))

search1(grids(0), costMaps(0))
search1(grids(1), costMaps(1))
search1(grids(2), costMaps(2))

search2(grids(0), costMaps(0))
search2(grids(1), costMaps(1))
search2(grids(2), costMaps(2))
