package aoc

enum Junction:
  case Blocked
  case NS, EW, NE, NW, SE, SW
  case NSE, NSW, NEW, SEW
  case NSEW

  def toChar = this match
    case Blocked => ' '
    case NS => '║'
    case EW => '═'
    case NE => '╚'
    case NW => '╝'
    case SE => '╔'
    case SW => '╗'
    case NSE => '╠'
    case NSW => '╣'
    case NEW => '╩'
    case SEW => '╦'
    case NSEW => '╬'

  def openTo: Set[Dir] =
    import aoc.Dir.*
    this match
      case Blocked => Set()
      case NS => Set(N,S)
      case EW => Set(E,W)
      case NE => Set(N,E)
      case NW => Set(N,W)
      case SE => Set(S,E)
      case SW => Set(S,W)
      case NSE => Set(N,S,E)
      case NSW => Set(N,S,W)
      case NEW => Set(N,E,W)
      case SEW => Set(S,E,W)
      case NSEW => Set(N,S,E,W)

object Junction:
  def forDir(d: Dir) = d match
    case Dir.N => Set(NS, NE, NW, NSE, NSW, NEW, NSEW)
    case Dir.S => Set(NS, SE, SW, NSE, NSW, SEW, NSEW)
    case Dir.E => Set(NE, SE, EW, NSE, NEW, SEW, NSEW)
    case Dir.W => Set(NW, SW, EW, NSW, NEW, SEW, NSEW)

  def from(connected: Set[Dir]): Junction =
    if Dir.values.forall(connected) then Junction.NSEW
    else if connected.isEmpty then Junction.Blocked
    else connected
      .map(Junction.forDir)
      .reduce(_ intersect _)
      .excl(Junction.NSEW)
      .head
