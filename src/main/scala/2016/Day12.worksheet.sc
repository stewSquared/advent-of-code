val input = aoc.util.input(2016, 12)

case class State(pc: Int, program: Vector[String], registers: Map[String, Int]):

  def halted = pc >= program.length

  def tick = this.copy(pc = pc+1)
  def jump(a: Int) = this.copy(pc = a)

  def setRegister(x: String, n: Int): State =
    this.copy(registers = registers.updated(x, n))

  def next: State = program(pc) match
    case s"cpy $x $y" =>
      this.setRegister(y, x.toIntOption.getOrElse(registers(x))).tick
    case s"inc $x" =>
      this.setRegister(x, registers(x) + 1).tick
    case s"dec $x" =>
      this.setRegister(x, registers(x) - 1).tick
    case s"jnz $x $y" =>
      if registers.get(x).getOrElse(x.toInt) == 0 then this.tick
      else this.jump(pc + y.toInt)

val start = State(pc = 0, program = input.toVector, registers = Map(
  "a" -> 0,
  "b" -> 0,
  "c" -> 0,
  "d" -> 0,
))

val endState = Iterator.iterate(start)(_.next).find(_.halted).get

val ans1 = endState.registers("a")

val ans2 = Iterator
  .iterate(start.setRegister("c", 1))(_.next)
  .find(_.halted).get
  .registers("a")



//
