package aoc.`2016`.`day11`

trait Item:
  def isChip: Boolean
  def ordinal: Int
  def matchingRTG = this match
    case Chip.A => RTG.A
    case Chip.B => RTG.B
    case Chip.C => RTG.C
    case Chip.D => RTG.D
    case Chip.E => RTG.E
    case x => x

enum Chip extends Item:
  case A, B, C, D, E
  val isChip = true
  override def toString = this match
    case A => "a"
    case B => "b"
    case C => "c"
    case D => "d"
    case E => "e"


enum RTG extends Item:
  case A, B, C, D, E
  val isChip = false

case class State(floor: Int, items: Map[Int, Set[Item]]):

  override def toString: String =
    items.toList.sortBy(-_._1).map:
      case (f, xs) =>
        val e = if f == floor then "[E]" else "[ ]"
        s"$e $f: ${xs.toList.sortBy(_.ordinal).mkString(" ")}"
    .mkString("\n")

  def heuristic: Int = items.map:
    case (f, xs) =>
      val chipsOnFloor = xs.count(_.isChip)
      if chipsOnFloor == 0 then 0 else
        chipsOnFloor * ((4 - f) * 2) + (floor-f).abs - (4 - f)
  .sum

  def isEnd: Boolean =
    items(1).isEmpty &&
    items(2).isEmpty &&
    items(3).isEmpty

  def moveUp(a: Item): State = moveItems(up = true, a)
  def moveDown(a: Item): State = moveItems(up = false, a)
  def moveUp(a: Item, b: Item): State = moveItems(up = true, a, b)
  def moveDown(a: Item, b: Item): State = moveItems(up = false, a, b)

  private def moveItems(up: Boolean, toMove: Item*): State =
    val newFloor = if up then floor + 1 else floor - 1
    this.copy(
      floor = newFloor,
      items
        .updated(floor, items(floor) -- toMove)
        .updated(newFloor, items(newFloor) ++ toMove)
    )

  def next: List[State] = List.from:
    for
      numItems <- List(1, 2)
      moving <- items(floor).toSeq.combinations(numItems)
      up <- List(true, false)
      if up || moving.forall(!_.isChip)
      if !(up && floor == 4)
      if !(!up && floor == 1)
      nextState = moveItems(up, moving*)
      if !nextState.chipsFry
    yield nextState

  def chipsFry: Boolean =
    items.values.forall: items =>
      val (chips, rtgs) = items.partition(_.isChip)
      rtgs.nonEmpty && (
        chips.exists: chip =>
          !rtgs.contains(chip.matchingRTG)
      )

def search(start: State): Int =
  import collection.mutable.{PriorityQueue, Map}
  import math.Ordering
  val cost = Map(start -> 0)
  val pq = PriorityQueue.empty[State](using Ordering.by(s => cost(s) + s.heuristic)).reverse

  var visiting = start
  while !visiting.isEnd do
    // println(s"cost: ${cost(visiting)}")
    // println(visiting)
    // println
    visiting.next.filterNot(cost.contains).foreach: s =>
      // println(s"found state:\n$s")
      cost(s) = cost(visiting) + 1
      pq.enqueue(s)
    visiting = pq.dequeue

  cost(visiting)


@main def day11(): Unit =
  val start = State(
    floor = 1,
    items = Map(
      1 -> (RTG.values.toSet + Chip.C + Chip.D + Chip.E),
      2 -> Set(Chip.A, Chip.B),
      3 -> Set.empty,
      4 -> Set.empty,
    )
  )

  val result = search:
    start
    // State(1, Map(
    //   1 -> Set(Chip.A, RTG.A, Chip.B, RTG.B, Chip.C, RTG.C),
    //   2 -> Set.empty,
    //   3 -> Set.empty,
    //   4 -> Set.empty,
    // ))

  println(s"result: $result")
