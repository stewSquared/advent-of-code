import aoc.{Point, Dir}

val input = aoc.util.input(2016, 4).toList
  .map(_.reverse.replaceFirst("-", "_").reverse)

input foreach println

case class Room(name: String, id: Int, checksum: String):
  val counts = name
    .filterNot(_ == '-')
    .groupMapReduce(identity)(_ => 1)(_ + _)

  def genCheck: String =
    counts.toList
      .sortBy:
        case (char, count) => -count -> char
      .take(5)
      .map(_._1)
      .mkString

  def isReal: Boolean = checksum == genCheck

  def decrypt: Room =
    def rot(c: Char) = ((c - 'a' + id) % 26 + 'a').toChar
    this.copy(name = name.map(c => if c.isLetter then rot(c) else c))

object Room:
  def parse(line: String) = line match
    case s"${name}_$id[$check]" => Room(name, id.toInt, check)

val rooms = input.map(Room.parse)

val validRooms = rooms.filter(_.isReal)

val ans1 = validRooms.map(_.id).sum

validRooms.map(_.decrypt.name) foreach println

val northPoleRoom = for
  room <- rooms
  if room.isReal
  name = room.decrypt.name
  if name.contains("north") && name.contains("pole")
yield room.id

val ans2 = northPoleRoom.head
