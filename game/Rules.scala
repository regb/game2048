package game2048

import stainless.annotation.{ghost => ghostOnly, opaque}
import stainless.covcollection._
import stainless.lang.{decreases, ghost, unfold}
import stainless.lang.StaticChecks._

// The rules of the game, without any platform: verified with Stainless.
//
// A tile is known by its rank: the tile of rank r shows 2^r, and 0 is an empty
// cell. Rows and columns go from 0 to 3, from the top left.

sealed abstract class Direction
case object Up extends Direction
case object Down extends Direction
case object Left extends Direction
case object Right extends Direction

object Rank {
  /** The largest tile that a game can reach is 131072. */
  final val Max = 17
  /** The tile to win: 2048. */
  final val Goal = 11

  def isValid(rank: Int): Boolean = 0 <= rank && rank <= Max

  /** What the tile shows: 2 to the power of the rank, and 0 for an empty cell. */
  @opaque
  def points(rank: Int): Int = {
    require(isValid(rank))
    if(rank == 0) 0 else 1 << rank
  }.ensuring(res => 0 <= res && res <= 131072 && (rank != 0 || res == 0))

  /** The most points that merging can have given on the way to this tile: all
    * of it built from tiles of 2. So the score is never more than the worth of
    * the board, and cannot overflow. */
  @opaque
  def worth(rank: Int): Int = {
    require(isValid(rank))
    if(rank == 0) 0 else (rank - 1) * (1 << rank)
  }.ensuring(res => 0 <= res && res <= 2097152 && (rank != 0 || res == 0))

  /** Merging two tiles keeps their points, and adds what the player gains to the worth. */
  @ghostOnly @opaque
  def mergingKeeps(rank: Int): Unit = {
    require(1 <= rank && rank < Max)
    unfold(points(rank))
    unfold(points(rank + 1))
    unfold(worth(rank))
    unfold(worth(rank + 1))
  }.ensuring(_ =>
    points(rank + 1) == points(rank) + points(rank) &&
    worth(rank + 1) == worth(rank) + worth(rank) + points(rank + 1)
  )

  def canMerge(a: Int, b: Int): Boolean = a == b && a != 0 && a < Max
}

/** Four cells, in the order in which tiles slide: towards `a`. */
final case class Line(a: Int, b: Int, c: Int, d: Int) {
  require(Rank.isValid(a) && Rank.isValid(b) && Rank.isValid(c) && Rank.isValid(d))

  def at(index: Int): Int = {
    require(0 <= index && index < 4)
    if(index == 0) a else if(index == 1) b else if(index == 2) c else d
  }.ensuring(res => Rank.isValid(res))

  def updated(index: Int, rank: Int): Line = {
    require(0 <= index && index < 4 && Rank.isValid(rank))
    if(index == 0) Line(rank, b, c, d)
    else if(index == 1) Line(a, rank, c, d)
    else if(index == 2) Line(a, b, rank, d)
    else Line(a, b, c, rank)
  }

  def reversed: Line = Line(d, c, b, a)

  @opaque
  def points: Int = {
    ghost(unfold(Sums.four(Rank.points(a), Rank.points(b), Rank.points(c), Rank.points(d))))
    Sums.four(Rank.points(a), Rank.points(b), Rank.points(c), Rank.points(d))
  }.ensuring(res => 0 <= res && res <= 524288)

  @opaque
  def worth: Int = {
    ghost(unfold(Sums.four(Rank.worth(a), Rank.worth(b), Rank.worth(c), Rank.worth(d))))
    Sums.four(Rank.worth(a), Rank.worth(b), Rank.worth(c), Rank.worth(d))
  }.ensuring(res => 0 <= res && res <= 8388608)

  /** The tiles, without the empty cells. */
  def tiles: List[Int] = {
    val fromD = if(d == 0) Nil else d :: Nil
    val fromC = if(c == 0) fromD else c :: fromD
    val fromB = if(b == 0) fromC else b :: fromC
    if(a == 0) fromB else a :: fromB
  }

  def isFull: Boolean = a != 0 && b != 0 && c != 0 && d != 0
  def hasPair: Boolean = Rank.canMerge(a, b) || Rank.canMerge(b, c) || Rank.canMerge(c, d)
  /** No empty cell before a tile. */
  def isPacked: Boolean = (a != 0 || b == 0) && (b != 0 || c == 0) && (c != 0 || d == 0)
  def isEmpty: Boolean = a == 0 && b == 0 && c == 0 && d == 0

  /** Slides all the tiles, and merges them. */
  @opaque
  def slid: Slide = {
    ghost(Line.slidingFollowsTheRules(this))
    ghost(Line.slidingChanges(this))
    sliding
  }.ensuring(res =>
    // The rules of the game
    res.line.tiles == Line.merged(tiles) && res.line.isPacked &&
    // It stays as it is only without a tile that can slide or merge, and otherwise makes room
    (res.line == this) == (isPacked && !hasPair) && (res.line == this || !res.line.isFull) &&
    res.line.points == points && res.line.worth == worth + res.gained &&
    // The animation: the tiles go to where the rules put them, and never pass one another
    res.goesFrom(this, 0) && res.goesFrom(this, 1) && res.goesFrom(this, 2) && res.goesFrom(this, 3) &&
    (a == 0 || b == 0 || res.toA <= res.toB) && (a == 0 || c == 0 || res.toA <= res.toC) &&
    (a == 0 || d == 0 || res.toA <= res.toD) && (b == 0 || c == 0 || res.toB <= res.toC) &&
    (b == 0 || d == 0 || res.toB <= res.toD) && (c == 0 || d == 0 || res.toC <= res.toD)
  )

  def sliding: Slide = {
    val start = Packed(Line(0, 0, 0, 0), 0, false, 0)
    val one = start.push(a)
    val two = one.push(b)
    val three = two.push(c)
    val four = three.push(d)
    ghost(Line.emptyIsNothing())
    ghost(unfold(points))
    ghost(unfold(worth))
    assert(four.line.points == Rank.points(a) + Rank.points(b) + Rank.points(c) + Rank.points(d))
    assert(four.came == Rank.worth(a) + Rank.worth(b) + Rank.worth(c) + Rank.worth(d))
    Slide(four.line, four.gained, one.last, two.last, three.last, four.last)
  }.ensuring(res => res.line.points == points && res.line.worth == worth + res.gained)
}

object Line {
  /** The rules of 2048, as a player would say them: going from the side the
    * tiles slide to, two equal tiles that follow each other become one, which
    * does not merge again. */
  def merged(tiles: List[Int]): List[Int] = {
    decreases(tiles)
    tiles match {
      case first :: second :: rest if Rank.canMerge(first, second) => (first + 1) :: merged(rest)
      case first :: rest => first :: merged(rest)
      case _ => tiles
    }
  }

  @ghostOnly @opaque
  def emptyIsNothing(): Unit = {
    unfold(Line(0, 0, 0, 0).points)
    unfold(Line(0, 0, 0, 0).worth)
  }.ensuring(_ => Line(0, 0, 0, 0).points == 0 && Line(0, 0, 0, 0).worth == 0)

  @ghostOnly @opaque
  def sums(line: Line): Unit = {
    unfold(line.points)
    unfold(line.worth)
    unfold(Sums.four(Rank.points(line.a), Rank.points(line.b), Rank.points(line.c), Rank.points(line.d)))
    unfold(Sums.four(Rank.worth(line.a), Rank.worth(line.b), Rank.worth(line.c), Rank.worth(line.d)))
  }.ensuring(_ =>
    line.points == Rank.points(line.a) + Rank.points(line.b) + Rank.points(line.c) + Rank.points(line.d) &&
    line.worth == Rank.worth(line.a) + Rank.worth(line.b) + Rank.worth(line.c) + Rank.worth(line.d)
  )

  /** A tile in an empty cell, or another one in place of a tile, changes the sums by the difference. */
  @ghostOnly @opaque
  def updatedAdds(line: Line, index: Int, rank: Int): Unit = {
    require(0 <= index && index < 4 && Rank.isValid(rank))
    sums(line)
    sums(line.updated(index, rank))
    Sums.replacing(
      index, Rank.points(line.a), Rank.points(line.b), Rank.points(line.c), Rank.points(line.d), Rank.points(rank),
      line.points, line.updated(index, rank).points
    )
    Sums.replacing(
      index, Rank.worth(line.a), Rank.worth(line.b), Rank.worth(line.c), Rank.worth(line.d), Rank.worth(rank),
      line.worth, line.updated(index, rank).worth
    )
  }.ensuring { _ =>
    val after = line.updated(index, rank)
    after.points == line.points - Rank.points(line.at(index)) + Rank.points(rank) &&
    after.worth == line.worth - Rank.worth(line.at(index)) + Rank.worth(rank)
  }

  @ghostOnly @opaque
  def reversingKeeps(line: Line): Unit = {
    sums(line)
    sums(line.reversed)
  }.ensuring(_ => line.reversed.points == line.points && line.reversed.worth == line.worth)

  @ghostOnly @opaque
  def slidingFollowsTheRules(line: Line): Unit = {
  }.ensuring(_ => line.sliding.line.tiles == merged(line.tiles) && line.sliding.line.isPacked)

  @ghostOnly @opaque
  def slidingChanges(line: Line): Unit = {
  }.ensuring { _ =>
    val after = line.sliding.line
    (after == line) == (line.isPacked && !line.hasPair) && (after == line || !after.isFull)
  }
}

/** The tiles that have slid so far: the first `size` cells of `line`. The last
  * one can merge with the next tile if it is `open`. */
final case class Packed(line: Line, size: Int, open: Boolean, gained: Int) {
  require(0 <= size && size <= 4 && (!open || size > 0) && 0 <= gained && gained <= line.worth)
  require((line.a != 0) == (size > 0) && (line.b != 0) == (size > 1) && (line.c != 0) == (size > 2) && (line.d != 0) == (size > 3))

  /** The worth of the tiles that came. */
  def came: Int = line.worth - gained

  /** Where the last tile is. */
  def last: Int = if(size == 0) 0 else size - 1

  /** The next cell slides, if it has a tile. */
  def push(rank: Int): Packed = {
    require(size < 4 && Rank.isValid(rank))
    if(rank == 0) this
    else if(open && Rank.canMerge(line.at(size - 1), rank)) {
      ghost(Rank.mergingKeeps(rank))
      ghost(Line.updatedAdds(line, size - 1, rank + 1))
      Packed(line.updated(size - 1, rank + 1), size, false, gained + Rank.points(rank + 1))
    } else {
      ghost(Line.updatedAdds(line, size, rank))
      Packed(line.updated(size, rank), size + 1, true, gained)
    }
  }.ensuring(res =>
    size <= res.size && res.size <= size + 1 &&
    res.line.points == line.points + Rank.points(rank) &&
    res.came == came + Rank.worth(rank)
  )
}

/** A line after its tiles slid. `toA` to `toD` say where the tile of each cell
  * went, which is what the animation shows. They say nothing for empty cells. */
final case class Slide(line: Line, gained: Int, toA: Int, toB: Int, toC: Int, toD: Int) {
  require(0 <= gained && gained <= line.worth)
  require(0 <= toA && toA < 4 && 0 <= toB && toB < 4 && 0 <= toC && toC < 4 && 0 <= toD && toD < 4)

  def to(index: Int): Int = {
    require(0 <= index && index < 4)
    if(index == 0) toA else if(index == 1) toB else if(index == 2) toC else toD
  }.ensuring(res => 0 <= res && res < 4)

  /** Where the tile that was at this place went shows it, or a merged one. */
  def goesFrom(before: Line, index: Int): Boolean = {
    require(0 <= index && index < 4)
    val arrived = line.at(to(index))
    before.at(index) == 0 ||
    (to(index) <= index && (arrived == before.at(index) || arrived == before.at(index) + 1))
  }
}

final case class Cell(row: Int, col: Int) {
  require(0 <= row && row < 4 && 0 <= col && col < 4)

  /** The same cell in `board.turned(direction)`, and back: `row` is then the
    * line, and `col` the place in it. */
  def turned(direction: Direction): Cell = direction match {
    case Left => this
    case Right => Cell(row, 3 - col)
    case Up => Cell(col, row)
    case Down => Cell(col, 3 - row)
  }
  def turnedBack(direction: Direction): Cell = {
    direction match {
      case Left => this
      case Right => Cell(row, 3 - col)
      case Up => Cell(col, row)
      case Down => Cell(3 - col, row)
    }
  }.ensuring(res => res.turned(direction) == this)

  /** Its place in `Cell.ofIndex`. */
  def index: Int = {
    row * 4 + col
  }.ensuring(res => 0 <= res && res < Cell.Count && Cell.ofIndex(res) == this)

  /** Whether going from here to the other cell is going in the direction, or staying. */
  def goes(direction: Direction, to: Cell): Boolean = direction match {
    case Left => to.row == row && to.col <= col
    case Right => to.row == row && to.col >= col
    case Up => to.col == col && to.row <= row
    case Down => to.col == col && to.row >= row
  }
}

object Cell {
  final val Count = 16

  /** The cells row by row. */
  def ofIndex(index: Int): Cell = {
    require(0 <= index && index < Count)
    Cell(index / 4, index % 4)
  }.ensuring(res => res.row * 4 + res.col == index)
}

final case class Board(r0: Line, r1: Line, r2: Line, r3: Line) {

  def row(index: Int): Line = {
    require(0 <= index && index < 4)
    if(index == 0) r0 else if(index == 1) r1 else if(index == 2) r2 else r3
  }

  def at(cell: Cell): Int = {
    row(cell.row).at(cell.col)
  }.ensuring(res => Rank.isValid(res))

  def updated(cell: Cell, rank: Int): Board = {
    require(Rank.isValid(rank))
    val line = row(cell.row).updated(cell.col, rank)
    if(cell.row == 0) Board(line, r1, r2, r3)
    else if(cell.row == 1) Board(r0, line, r2, r3)
    else if(cell.row == 2) Board(r0, r1, line, r3)
    else Board(r0, r1, r2, line)
  }

  /** The sum of the tiles. */
  @opaque
  def points: Int = {
    ghost(unfold(Sums.four(r0.points, r1.points, r2.points, r3.points)))
    Sums.four(r0.points, r1.points, r2.points, r3.points)
  }.ensuring(res => 0 <= res && res <= 2097152)

  @opaque
  def worth: Int = {
    ghost(unfold(Sums.four(r0.worth, r1.worth, r2.worth, r3.worth)))
    Sums.four(r0.worth, r1.worth, r2.worth, r3.worth)
  }.ensuring(res => 0 <= res && res <= 33554432)

  def isEmpty: Boolean = r0.isEmpty && r1.isEmpty && r2.isEmpty && r3.isEmpty
  def isFull: Boolean = r0.isFull && r1.isFull && r2.isFull && r3.isFull

  def mirrored: Board = Board(r0.reversed, r1.reversed, r2.reversed, r3.reversed)

  def transposed: Board = Board(
    Line(r0.a, r1.a, r2.a, r3.a),
    Line(r0.b, r1.b, r2.b, r3.b),
    Line(r0.c, r1.c, r2.c, r3.c),
    Line(r0.d, r1.d, r2.d, r3.d)
  )

  /** The board as seen when the tiles slide to the left. */
  def turned(direction: Direction): Board = direction match {
    case Left => this
    case Right => mirrored
    case Up => transposed
    case Down => transposed.mirrored
  }
  def turnedBack(direction: Direction): Board = direction match {
    case Left => this
    case Right => mirrored
    case Up => transposed
    case Down => mirrored.transposed
  }

  /** Whether no line has a tile that can slide to the left, or merge. */
  def isStill: Boolean = {
    r0.isPacked && !r0.hasPair && r1.isPacked && !r1.hasPair && r2.isPacked && !r2.hasPair && r3.isPacked && !r3.hasPair
  }

  /** Slides all the tiles. */
  @opaque
  def slid(direction: Direction): Move = {
    val lines = turned(direction)
    val s0 = lines.r0.slid
    val s1 = lines.r1.slid
    val s2 = lines.r2.slid
    val s3 = lines.r3.slid
    val slidLines = Board(s0.line, s1.line, s2.line, s3.line)
    ghost(Board.sums(lines))
    ghost(Board.sums(slidLines))
    ghost(Sums.pairing(
      lines.r0.worth, lines.r1.worth, lines.r2.worth, lines.r3.worth, s0.gained, s1.gained, s2.gained, s3.gained,
      s0.line.worth, s1.line.worth, s2.line.worth, s3.line.worth, lines.worth, slidLines.worth
    ))
    assert(slidLines.points == lines.points)
    assert(slidLines.worth == lines.worth + (s0.gained + s1.gained + s2.gained + s3.gained))
    assert((slidLines == lines) == lines.isStill)
    assert(slidLines == lines || !slidLines.isFull)
    ghost(Board.turningKeeps(this, direction))
    ghost(Board.turningBackKeeps(slidLines, direction))
    Move(this, direction, s0, s1, s2, s3, slidLines.turnedBack(direction))
  }.ensuring { res =>
    val lines = turned(direction)
    res.before == this && res.direction == direction &&
    // Each line follows the rules
    res.s0 == lines.r0.slid && res.s1 == lines.r1.slid && res.s2 == lines.r2.slid && res.s3 == lines.r3.slid &&
    res.after.turned(direction) == Board(res.s0.line, res.s1.line, res.s2.line, res.s3.line) &&
    (res.after == this) == lines.isStill && (res.after == this || !res.after.isFull) &&
    res.after.points == points && res.after.worth == worth + res.gained
  }

  /** Whether a move in this direction does something. */
  def canSlide(direction: Direction): Boolean = slid(direction).after != this

  /** Whether two tiles next to each other are equal. */
  def hasPair: Boolean = {
    val columns = transposed
    r0.hasPair || r1.hasPair || r2.hasPair || r3.hasPair ||
    columns.r0.hasPair || columns.r1.hasPair || columns.r2.hasPair || columns.r3.hasPair
  }

  /** No move is possible: see `Board.stuckIsNoMove`. */
  def isStuck: Boolean = isFull && !hasPair

  def has(rank: Int): Boolean = {
    def in(line: Line): Boolean = line.a >= rank || line.b >= rank || line.c >= rank || line.d >= rank
    in(r0) || in(r1) || in(r2) || in(r3)
  }

  /** The number of empty cells from a cell on. */
  def freeFrom(index: Int): Int = {
    require(0 <= index && index <= Cell.Count)
    decreases(Cell.Count - index)
    if(index == Cell.Count) 0
    else freeFrom(index + 1) + (if(at(Cell.ofIndex(index)) == 0) 1 else 0)
  }.ensuring(res => 0 <= res && res <= Cell.Count - index)

  /** The empty cell after `skipped` other ones. */
  def free(index: Int, skipped: Int): Cell = {
    require(0 <= index && index < Cell.Count && 0 <= skipped && skipped < freeFrom(index))
    decreases(Cell.Count - index)
    val cell = Cell.ofIndex(index)
    if(at(cell) != 0) free(index + 1, skipped)
    else if(skipped == 0) cell
    else free(index + 1, skipped - 1)
  }.ensuring(res => at(res) == 0)

  /** The number of empty cells from a cell on, before another one. */
  def freeBetween(index: Int, end: Int): Int = {
    require(0 <= index && index <= end && end <= Cell.Count)
    decreases(end - index)
    if(index == end) 0
    else freeBetween(index + 1, end) + (if(at(Cell.ofIndex(index)) == 0) 1 else 0)
  }.ensuring(res => 0 <= res && res <= end - index)

  /** A new tile in an empty cell, chosen by `dice`. */
  @opaque
  def withNewTile(dice: Dice): Spawn = {
    require(!isFull)
    ghost(Board.freeWhenNotFull(this))
    val cell = free(0, dice.below(if(freeFrom(0) > 1) freeFrom(0) - 1 else 1))
    val rank = dice.rank
    ghost(Board.updatedAdds(this, cell, rank))
    Spawn(cell, updated(cell, rank))
  }.ensuring(res =>
    at(res.cell) == 0 && res.board == updated(res.cell, dice.rank) && !res.board.isEmpty &&
    res.board.points == points + Rank.points(dice.rank) &&
    res.board.worth == worth + Rank.worth(dice.rank)
  )
}

/** Sums in another order: a solver finds them hard in the middle of anything else. */
object Sums {
  def isSmall(n: Int): Boolean = 0 <= n && n <= 16777216

  /** `after` is the sum `before` with another number at `index`. */
  @ghostOnly @opaque
  def replacing(index: Int, a: Int, b: Int, c: Int, d: Int, other: Int, before: Int, after: Int): Unit = {
    require(0 <= index && index < 4 && isSmall(a) && isSmall(b) && isSmall(c) && isSmall(d) && isSmall(other))
    require(before == a + b + c + d)
    require(after == (
      if(index == 0) other + b + c + d else if(index == 1) a + other + c + d
      else if(index == 2) a + b + other + d else a + b + c + other
    ))
  }.ensuring(_ => after == before - (if(index == 0) a else if(index == 1) b else if(index == 2) c else d) + other)

  @ghostOnly @opaque
  def adding(a: Int, b: Int, c: Int, d: Int, before: Int, after: Int, added: Int): Unit = {
    require(isSmall(a) && isSmall(b) && isSmall(c) && isSmall(d) && isSmall(before) && isSmall(added) && after == before + added)
  }.ensuring(_ =>
    (a != before || after + b + c + d == a + b + c + d + added) && (b != before || a + after + c + d == a + b + c + d + added) &&
    (c != before || a + b + after + d == a + b + c + d + added) && (d != before || a + b + c + after == a + b + c + d + added)
  )

  /** `after` is the sum `before` with something added to each number. */
  @ghostOnly @opaque
  def pairing(
    a: Int, b: Int, c: Int, d: Int, a1: Int, b1: Int, c1: Int, d1: Int, a2: Int, b2: Int, c2: Int, d2: Int, before: Int, after: Int
  ): Unit = {
    require(isSmall(a) && isSmall(b) && isSmall(c) && isSmall(d) && isSmall(a1) && isSmall(b1) && isSmall(c1) && isSmall(d1))
    require(a2 == a + a1 && b2 == b + b1 && c2 == c + c1 && d2 == d + d1)
    require(before == a + b + c + d && after == a2 + b2 + c2 + d2)
  }.ensuring(_ => after == before + (a1 + b1 + c1 + d1))

  @opaque
  def four(a: Int, b: Int, c: Int, d: Int): Int = {
    require(isSmall(a) && isSmall(b) && isSmall(c) && isSmall(d))
    a + b + c + d
  }.ensuring(res => 0 <= res && res <= 67108864 && (res <= 8388608 || !isTiny(a) || !isTiny(b) || !isTiny(c) || !isTiny(d)))

  /** The points or the worth of a tile. */
  def isTiny(n: Int): Boolean = 0 <= n && n <= 2097152

  /** Adding two rows, column by column. */
  @ghostOnly @opaque
  def fourAdds(a: Int, b: Int, c: Int, d: Int, a1: Int, b1: Int, c1: Int, d1: Int): Unit = {
    require(0 <= a && a <= 6291456 && 0 <= b && b <= 6291456 && 0 <= c && c <= 6291456 && 0 <= d && d <= 6291456)
    require(isTiny(a1) && isTiny(b1) && isTiny(c1) && isTiny(d1))
    unfold(four(a, b, c, d))
    unfold(four(a1, b1, c1, d1))
    unfold(four(a + a1, b + b1, c + c1, d + d1))
  }.ensuring(_ => four(a + a1, b + b1, c + c1, d + d1) == four(a, b, c, d) + four(a1, b1, c1, d1))

  @ghostOnly @opaque
  def addingRows(
    a0: Int, b0: Int, c0: Int, d0: Int, a1: Int, b1: Int, c1: Int, d1: Int,
    a2: Int, b2: Int, c2: Int, d2: Int, a3: Int, b3: Int, c3: Int, d3: Int
  ): Unit = {
    require(isTiny(a0) && isTiny(b0) && isTiny(c0) && isTiny(d0))
    require(isTiny(a1) && isTiny(b1) && isTiny(c1) && isTiny(d1))
    require(isTiny(a2) && isTiny(b2) && isTiny(c2) && isTiny(d2))
    require(isTiny(a3) && isTiny(b3) && isTiny(c3) && isTiny(d3))
    val a01 = a0 + a1
    val b01 = b0 + b1
    val c01 = c0 + c1
    val d01 = d0 + d1
    fourAdds(a0, b0, c0, d0, a1, b1, c1, d1)
    val a02 = a01 + a2
    val b02 = b01 + b2
    val c02 = c01 + c2
    val d02 = d01 + d2
    fourAdds(a01, b01, c01, d01, a2, b2, c2, d2)
    fourAdds(a02, b02, c02, d02, a3, b3, c3, d3)
  }.ensuring(_ =>
    four(a0 + a1 + a2 + a3, b0 + b1 + b2 + b3, c0 + c1 + c2 + c3, d0 + d1 + d2 + d3) ==
    four(a0, b0, c0, d0) + four(a1, b1, c1, d1) + four(a2, b2, c2, d2) + four(a3, b3, c3, d3)
  )

  /** The sum of the rows is the sum of the columns. */
  @ghostOnly @opaque
  def byColumns(
    a0: Int, b0: Int, c0: Int, d0: Int, a1: Int, b1: Int, c1: Int, d1: Int,
    a2: Int, b2: Int, c2: Int, d2: Int, a3: Int, b3: Int, c3: Int, d3: Int
  ): Unit = {
    require(isTiny(a0) && isTiny(b0) && isTiny(c0) && isTiny(d0))
    require(isTiny(a1) && isTiny(b1) && isTiny(c1) && isTiny(d1))
    require(isTiny(a2) && isTiny(b2) && isTiny(c2) && isTiny(d2))
    require(isTiny(a3) && isTiny(b3) && isTiny(c3) && isTiny(d3))
    addingRows(a0, b0, c0, d0, a1, b1, c1, d1, a2, b2, c2, d2, a3, b3, c3, d3)
    unfold(four(a0, a1, a2, a3))
    unfold(four(b0, b1, b2, b3))
    unfold(four(c0, c1, c2, c3))
    unfold(four(d0, d1, d2, d3))
    unfold(four(four(a0, b0, c0, d0), four(a1, b1, c1, d1), four(a2, b2, c2, d2), four(a3, b3, c3, d3)))
  }.ensuring(_ =>
    four(four(a0, b0, c0, d0), four(a1, b1, c1, d1), four(a2, b2, c2, d2), four(a3, b3, c3, d3)) ==
    four(four(a0, a1, a2, a3), four(b0, b1, b2, b3), four(c0, c1, c2, c3), four(d0, d1, d2, d3))
  )
}

object Board {
  final val Empty = Board(Line(0, 0, 0, 0), Line(0, 0, 0, 0), Line(0, 0, 0, 0), Line(0, 0, 0, 0))

  @ghostOnly @opaque
  def turningKeeps(board: Board, direction: Direction): Unit = {
    transposingKeeps(board)
    mirroringKeeps(board)
    mirroringKeeps(board.transposed)
  }.ensuring { _ =>
    val turned = board.turned(direction)
    turned.points == board.points && turned.worth == board.worth && turned.isFull == board.isFull &&
    turned.turnedBack(direction) == board
  }

  @ghostOnly @opaque
  def turningBackKeeps(board: Board, direction: Direction): Unit = {
    transposingKeeps(board)
    mirroringKeeps(board)
    transposingKeeps(board.mirrored)
  }.ensuring { _ =>
    val back = board.turnedBack(direction)
    back.points == board.points && back.worth == board.worth && back.isFull == board.isFull &&
    back.turned(direction) == board
  }

  @ghostOnly @opaque
  def sums(board: Board): Unit = {
    unfold(board.points)
    unfold(board.worth)
    unfold(Sums.four(board.r0.points, board.r1.points, board.r2.points, board.r3.points))
    unfold(Sums.four(board.r0.worth, board.r1.worth, board.r2.worth, board.r3.worth))
  }.ensuring(_ =>
    board.points == board.r0.points + board.r1.points + board.r2.points + board.r3.points &&
    board.worth == board.r0.worth + board.r1.worth + board.r2.worth + board.r3.worth
  )

  @ghostOnly @opaque
  def mirroringKeeps(board: Board): Unit = {
    Line.reversingKeeps(board.r0)
    Line.reversingKeeps(board.r1)
    Line.reversingKeeps(board.r2)
    Line.reversingKeeps(board.r3)
    sums(board)
    sums(board.mirrored)
  }.ensuring { _ =>
    val other = board.mirrored
    other.points == board.points && other.worth == board.worth && other.isFull == board.isFull && other.mirrored == board
  }

  @ghostOnly @opaque
  def transposingKeeps(board: Board): Unit = {
    transposingKeepsPoints(board)
    transposingKeepsWorth(board)
  }.ensuring { _ =>
    val other = board.transposed
    other.points == board.points && other.worth == board.worth && other.isFull == board.isFull && other.transposed == board
  }

  @ghostOnly @opaque
  def transposingKeepsPoints(board: Board): Unit = {
    val other = board.transposed
    unfold(board.points)
    unfold(board.r0.points)
    unfold(board.r1.points)
    unfold(board.r2.points)
    unfold(board.r3.points)
    unfold(other.points)
    unfold(other.r0.points)
    unfold(other.r1.points)
    unfold(other.r2.points)
    unfold(other.r3.points)
    Sums.byColumns(
      Rank.points(board.r0.a), Rank.points(board.r0.b), Rank.points(board.r0.c), Rank.points(board.r0.d),
      Rank.points(board.r1.a), Rank.points(board.r1.b), Rank.points(board.r1.c), Rank.points(board.r1.d),
      Rank.points(board.r2.a), Rank.points(board.r2.b), Rank.points(board.r2.c), Rank.points(board.r2.d),
      Rank.points(board.r3.a), Rank.points(board.r3.b), Rank.points(board.r3.c), Rank.points(board.r3.d)
    )
  }.ensuring(_ => board.transposed.points == board.points)

  @ghostOnly @opaque
  def transposingKeepsWorth(board: Board): Unit = {
    val other = board.transposed
    unfold(board.worth)
    unfold(board.r0.worth)
    unfold(board.r1.worth)
    unfold(board.r2.worth)
    unfold(board.r3.worth)
    unfold(other.worth)
    unfold(other.r0.worth)
    unfold(other.r1.worth)
    unfold(other.r2.worth)
    unfold(other.r3.worth)
    Sums.byColumns(
      Rank.worth(board.r0.a), Rank.worth(board.r0.b), Rank.worth(board.r0.c), Rank.worth(board.r0.d),
      Rank.worth(board.r1.a), Rank.worth(board.r1.b), Rank.worth(board.r1.c), Rank.worth(board.r1.d),
      Rank.worth(board.r2.a), Rank.worth(board.r2.b), Rank.worth(board.r2.c), Rank.worth(board.r2.d),
      Rank.worth(board.r3.a), Rank.worth(board.r3.b), Rank.worth(board.r3.c), Rank.worth(board.r3.d)
    )
  }.ensuring(_ => board.transposed.worth == board.worth)

  /** `Cell.turned` and `Board.turned` agree. */
  @ghostOnly @opaque
  def turnedCell(board: Board, direction: Direction, cell: Cell): Unit = {
  }.ensuring(_ => board.turned(direction).at(cell.turned(direction)) == board.at(cell))

  /** The game ends exactly when no direction does anything. */
  @ghostOnly @opaque
  def stuckIsNoMove(board: Board): Unit = {
    require(!board.isEmpty)
    stuckIsStill(board)
    slidesUnlessStill(board, Left)
    slidesUnlessStill(board, Right)
    slidesUnlessStill(board, Up)
    slidesUnlessStill(board, Down)
  }.ensuring(_ => board.isStuck ==
    (!board.canSlide(Left) && !board.canSlide(Right) && !board.canSlide(Up) && !board.canSlide(Down)))

  @ghostOnly @opaque
  def slidesUnlessStill(board: Board, direction: Direction): Unit = {
  }.ensuring(_ => board.canSlide(direction) == !board.turned(direction).isStill)

  @ghostOnly @opaque
  def stuckIsStill(board: Board): Unit = {
    require(!board.isEmpty)
    stillBothWays(board)
    stillBothWays(board.transposed)
  }.ensuring(_ => board.isStuck ==
    (board.turned(Left).isStill && board.turned(Right).isStill && board.turned(Up).isStill && board.turned(Down).isStill))

  /** Lines that stay as they are both ways are full, or empty. */
  @ghostOnly @opaque
  def stillBothWays(board: Board): Unit = {
  }.ensuring { _ =>
    def still(line: Line): Boolean = (line.isFull || line.isEmpty) && !line.hasPair
    (board.isStill && board.mirrored.isStill) == (still(board.r0) && still(board.r1) && still(board.r2) && still(board.r3))
  }

  @ghostOnly @opaque
  def freeWhenNotFull(board: Board): Unit = {
    require(!board.isFull)
  }.ensuring(_ => board.freeFrom(0) > 0)

  /** A new tile can go to every empty cell: each one has its own number. */
  @ghostOnly @opaque
  def freeReaches(board: Board, index: Int, cell: Cell): Unit = {
    require(0 <= index && index <= cell.index && board.at(cell) == 0)
    decreases(Cell.Count - index)
    if(index < cell.index) freeReaches(board, index + 1, cell)
  }.ensuring { _ =>
    val skipped = board.freeBetween(index, cell.index)
    skipped < board.freeFrom(index) && board.free(index, skipped) == cell
  }

  /** And each number has its own cell, so all of the empty cells are as likely. */
  @ghostOnly @opaque
  def freeIsUnique(board: Board, index: Int, skipped: Int): Unit = {
    require(0 <= index && index < Cell.Count && 0 <= skipped && skipped < board.freeFrom(index))
    decreases(Cell.Count - index)
    val isFree = board.at(Cell.ofIndex(index)) == 0
    if(!isFree) freeIsUnique(board, index + 1, skipped)
    else if(skipped > 0) freeIsUnique(board, index + 1, skipped - 1)
  }.ensuring { _ =>
    val cell = board.free(index, skipped)
    index <= cell.index && board.freeBetween(index, cell.index) == skipped
  }

  /** For each empty cell, there is a dice that puts the new tile in it, a 2 or a 4. */
  @ghostOnly @opaque
  def newTileReaches(board: Board, cell: Cell, kind: Int): Unit = {
    require(board.at(cell) == 0 && !board.isFull)
    freeReaches(board, 0, cell)
    unfold(board.withNewTile(Dice(board.freeBetween(0, cell.index), kind)))
  }.ensuring(_ => board.withNewTile(Dice(board.freeBetween(0, cell.index), kind)).cell == cell)

  @ghostOnly @opaque
  def updatedAdds(board: Board, cell: Cell, rank: Int): Unit = {
    require(Rank.isValid(rank) && rank != 0 && board.at(cell) == 0)
    val line = board.row(cell.row)
    val after = line.updated(cell.col, rank)
    Line.updatedAdds(line, cell.col, rank)
    sums(board)
    sums(board.updated(cell, rank))
    Sums.adding(board.r0.points, board.r1.points, board.r2.points, board.r3.points, line.points, after.points, Rank.points(rank))
    Sums.adding(board.r0.worth, board.r1.worth, board.r2.worth, board.r3.worth, line.worth, after.worth, Rank.worth(rank))
  }.ensuring { _ =>
    val after = board.updated(cell, rank)
    !after.isEmpty && after.at(cell) == rank &&
    after.points == board.points + Rank.points(rank) && after.worth == board.worth + Rank.worth(rank)
  }

  /** A new tile changes no other cell. */
  @ghostOnly @opaque
  def updatedKeeps(board: Board, cell: Cell, rank: Int, other: Cell): Unit = {
    require(Rank.isValid(rank) && other != cell)
  }.ensuring(_ => board.updated(cell, rank).at(other) == board.at(other))
}

/** Two random numbers, any ones. */
final case class Dice(place: Int, kind: Int) {
  def below(count: Int): Int = {
    require(count > 0)
    (place & Int.MaxValue) % count
  }.ensuring(res => 0 <= res && res < count)

  /** A 4 one time out of ten, and otherwise a 2. */
  def rank: Int = {
    if((kind & Int.MaxValue) % 10 == 0) 2 else 1
  }.ensuring(res => res == 1 || res == 2)
}

final case class Spawn(cell: Cell, board: Board)

/** All the tiles slid in a direction. */
final case class Move(before: Board, direction: Direction, s0: Slide, s1: Slide, s2: Slide, s3: Slide, after: Board) {

  def slide(index: Int): Slide = {
    require(0 <= index && index < 4)
    if(index == 0) s0 else if(index == 1) s1 else if(index == 2) s2 else s3
  }

  /** The points of the tiles that merged. */
  def gained: Int = {
    s0.gained + s1.gained + s2.gained + s3.gained
  }.ensuring(res => 0 <= res && res <= 33554432)

  /** Where the tile of a cell went. */
  def to(cell: Cell): Cell = {
    val turned = cell.turned(direction)
    Cell(turned.row, slide(turned.row).to(turned.col)).turnedBack(direction)
  }

  /** Whether the tile of a cell became another one. */
  def merges(cell: Cell): Boolean = before.at(cell) != 0 && after.at(to(cell)) != before.at(cell)

  /** Whether a tile, from a cell on, became another one in this cell. */
  def mergesInto(cell: Cell, index: Int): Boolean = {
    require(0 <= index && index <= Cell.Count)
    decreases(Cell.Count - index)
    index < Cell.Count && ((merges(Cell.ofIndex(index)) && to(Cell.ofIndex(index)) == cell) || mergesInto(cell, index + 1))
  }
}

object Move {
  /** Tiles go in the direction of the move: rows go down, and columns to the right. */
  @ghostOnly @opaque
  def goesInDirection(board: Board, direction: Direction, cell: Cell): Unit = {
    require(board.at(cell) != 0)
    Board.turnedCell(board, direction, cell)
  }.ensuring(_ => cell.goes(direction, board.slid(direction).to(cell)))

  /** What the animation shows is what the rules did. */
  @ghostOnly @opaque
  def goesToItsTile(board: Board, direction: Direction, cell: Cell): Unit = {
    require(board.at(cell) != 0)
    Board.turnedCell(board, direction, cell)
    Board.turnedCell(board.slid(direction).after, direction, board.slid(direction).to(cell))
  }.ensuring { _ =>
    val move = board.slid(direction)
    val arrived = move.after.at(move.to(cell))
    arrived == board.at(cell) || arrived == board.at(cell) + 1
  }
}

sealed abstract class Phase
case object Playing extends Phase
/** There is a tile of 2048: the player can go on. */
case object Won extends Phase
case object Over extends Phase

/** A state of the game. */
final case class Game(board: Board, score: Int, best: Int, goesOn: Boolean) {
  require(!board.isEmpty && 0 <= score && score <= board.worth && score <= best)

  def phase: Phase =
    if(board.has(Rank.Goal) && !goesOn) Won
    else if(board.isStuck) Over
    else Playing

  /** The player keeps on playing after 2048. */
  def continued: Game = Game(board, score, best, true)

  /** The player moves, or None if nothing would change. */
  def play(direction: Direction, dice: Dice): Option[Turn] = {
    val move = board.slid(direction)
    if(phase != Playing || move.after == board) None
    else {
      val spawn = move.after.withNewTile(dice)
      val points = score + move.gained
      val top = if(points > best) points else best
      Some(Turn(move, spawn.cell, Game(spawn.board, points, top, goesOn)))
    }
  }.ensuring(_ match {
    case Some(turn) =>
      phase == Playing && board.canSlide(direction) && turn.move == board.slid(direction) &&
      turn.move.after.at(turn.spawned) == 0 &&
      // The tiles only ever add up to the new ones.
      turn.after.board.points == board.points + Rank.points(dice.rank) &&
      turn.after.score == score + turn.move.gained &&
      turn.after.best == (if(turn.after.score > best) turn.after.score else best)
    case None => phase != Playing || !board.canSlide(direction)
  })
}

final case class Turn(move: Move, spawned: Cell, after: Game)

object Game {
  /** A new game: two tiles. */
  def start(first: Dice, second: Dice, best: Int): Game = {
    require(best >= 0)
    val one = Board.Empty.withNewTile(first).board
    ghost(oneTileLeavesRoom(first))
    ghost(emptyIsNothing())
    Game(one.withNewTile(second).board, 0, best, false)
  }.ensuring(res => res.score == 0 && res.best == best &&
    res.board.points == Rank.points(first.rank) + Rank.points(second.rank))

  @ghostOnly @opaque
  def emptyIsNothing(): Unit = {
    Line.emptyIsNothing()
    unfold(Board.Empty.points)
  }.ensuring(_ => Board.Empty.points == 0)

  @ghostOnly @opaque
  def oneTileLeavesRoom(dice: Dice): Unit = {
  }.ensuring(_ => !Board.Empty.withNewTile(dice).board.isFull)
}
