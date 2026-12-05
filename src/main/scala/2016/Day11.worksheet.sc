import aoc.`2016`.`day11`.*

val start = State(
  floor = 1,
  items = Map(
    1 -> (RTG.values.toSet + Chip.C + Chip.D + Chip.E),
    2 -> Set(Chip.A, Chip.B),
    3 -> Set.empty,
    4 -> Set.empty,
  )
)

val endState = State(
  floor = 4,
  items = Map(
    1 -> Set.empty,
    2 -> Set.empty,
    3 -> Set.empty,
    4 -> (RTG.values.toSet union Chip.values.toSet),
  )
)

State(2, Map(
  1 -> Set.empty,
  2 -> Set(Chip.A, RTG.A, Chip.B, RTG.B),
  3 -> Set.empty,
  4 -> Set.empty,
)).next.foreach: s =>
  println(s)
  println()

search:
  endState
    .moveDown(Chip.A, RTG.A)
    .moveDown(Chip.A, RTG.A)
    .moveDown(RTG.A)

search:
  State(1, Map(
    1 -> Set(Chip.A, RTG.A),
    2 -> Set.empty,
    3 -> Set.empty,
    4 -> Set.empty,
  ))

search:
  State(1, Map(
    1 -> Set(Chip.A, RTG.A, Chip.B, RTG.B),
    2 -> Set.empty,
    3 -> Set.empty,
    4 -> Set.empty,
  ))

search:
  State(1, Map(
    1 -> Set(Chip.A, RTG.A, Chip.B, RTG.B, Chip.C, RTG.C),
    2 -> Set.empty,
    3 -> Set.empty,
    4 -> Set.empty,
  ))
