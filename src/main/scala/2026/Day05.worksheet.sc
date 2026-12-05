val input = aoc.util.input(2026, 5).head

val buttons = input.split(' ').toList

def press(time: Int, button: String): Int =
  val newTime = button match
    case s"[*$n]" => time * n.toInt
    case s"[/$n]" => time / n.toInt
    case s"[$a->$b]" => time.toString.replace(a, b).toInt
    case s"[oct]" => time.toOctalString.toInt
    case s"[bksp]" =>
      val deleted = time.toString.init
      if deleted.isEmpty then 0 else deleted.toInt
    case s"[$n]" => (time.toString + n).toInt
    case _ => throw new Exception(s"bad button: $button")
  if newTime.toString.length > 4 then time else newTime

def reachableFrom(n: Int): List[Int] =
  buttons.map(press(n, _))

// Iterator.iterate(List(0)): ns =>
//   ns.flatMap(reachableFrom)

val reachable1 = for
  a <- buttons
  b <- buttons
  c <- buttons
  comb <- List(List(a, b, c), List(a, b), List(a))
yield comb.foldLeft(0)(press)

val ans1 = reachable1.distinct.sum

def search(): Int =
  import collection.mutable.{Queue, Set}
  val queue = Queue(0)
  val found = Set(0)
  var searching: Int = -1 // <- not used
  while queue.nonEmpty do
    searching = queue.dequeue()
    reachableFrom(searching).filterNot(found).foreach: n =>
      found += n
      queue.enqueue(n)

  found.sum

val ans2 = search()
