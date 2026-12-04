val input = aoc.util.input(2016, 10)

enum Receiver:
  case Bot(id: Int)
  case Output(id: Int)

import Receiver.*

input
  .filter(_.startsWith("value"))
  // .filter(_.contains("output"))
  .sorted foreach println

object Receiver:
  def apply(s: String): Receiver = s match
    case s"bot $id" => Bot(id.toInt)
    case s"output $id" => Output(id.toInt)

val botGives = Map.from[Int, (Receiver, Receiver)]:
  input.collect:
    case s"bot $n gives low to $l and high to $h" =>
      n.toInt -> (Receiver(l), Receiver(h))

type State = Map[Receiver, List[Int]]

val startState: Map[Receiver, List[Int]] =
  input.toList.collect:
    case s"value $n goes to bot $id" =>
      Bot(id.toInt) -> n.toInt
  .groupMap(_._1)(_._2)
  .withDefaultValue(Nil)

def step(state: State): State =
  val hasTwo = state.collect:
    case (bot: Bot, chips) if chips.sizeIs == 2 => bot -> chips

  hasTwo.foldLeft(state):
    case (state, (bot, List(a, b))) =>
      val low = a min b
      val high = a max b
      val (lowTarget, highTarget) = botGives(bot.id)
      state
        .updated(bot, Nil)
        .updated(lowTarget, low::state(lowTarget))
        .updated(highTarget, high::state(highTarget))

val states = LazyList.iterate(startState)(step)

val comparisons = states.flatMap: state =>
  // todo: find bots, not outputs
  state.collect:
    case (b: Bot, List(61, 17)) => b
    case (b: Bot, List(17, 61)) => b

val ans1 = comparisons.head

// assume no bot just hoards chips
val endState = states.find: s =>
  s.forall:
    case (b: Bot, chips) => chips.isEmpty
    case _ => true
.get

val ans2 =
  endState(Output(0)).head *
  endState(Output(1)).head *
  endState(Output(2)).head

endState.collect:
  case (Output(id), chips) => id -> chips
.toList
.sorted
.foreach(println)
