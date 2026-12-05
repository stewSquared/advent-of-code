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

search:
  endState
    .moveDown(Chip.A, RTG.A)
    .moveDown(Chip.A, RTG.A)
    .moveDown(RTG.A)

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

State(2, Map(
  1 -> Set.empty,
  2 -> Set(Chip.A, RTG.A, Chip.B, RTG.B),
  3 -> Set.empty,
  4 -> Set.empty,
)).next foreach println

val result = search:
  State(1, Map(
    1 -> Set(Chip.A, RTG.A, Chip.B, RTG.B),
    2 -> Set.empty,
    3 -> Set.empty,
    4 -> Set.empty,
  ))

println(s"result: $result")

// val ans2 = search(start)
