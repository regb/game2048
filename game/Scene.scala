package game2048

import stainless.annotation.{ghost => ghostOnly, opaque}
import stainless.covcollection._
import stainless.lang.{decreases, ghost, unfold}
import stainless.lang.StaticChecks._

// What a frame shows, as a list of things to draw, from the first one to the
// last. `View` draws the list, and what is in it is verified with Stainless.

sealed abstract class Text
final case class Words(text: String) extends Text
final case class Number(number: Int) extends Text

sealed abstract class Item
/** A box with round corners. */
final case class Panel(box: Box, corner: Int, shade: Shade) extends Item {
  require(corner >= 0)
}
/** A text in the middle of a box, on one line, as large as `size` if it fits. */
final case class Label(box: Box, text: Text, size: Int, shade: Shade) extends Item {
  require(0 < size && size <= Layout.MaxPixels)
}
/** A tile, with its own colors and number. */
final case class Tile(box: Box, rank: Int) {
  require(1 <= rank && rank <= Rank.Max && box.height <= Layout.MaxPixels)

  def shade: Shade = Shade.tile(rank)
  def textShade: Shade = {
    Shade.tileText(rank)
  }.ensuring(res => res.isReadableOn(shade))
  def number: Int = Rank.points(rank)
}
final case class Drawn(tile: Tile) extends Item
/** What is under it can still be seen. */
final case class Veil(box: Box) extends Item

object Scene {
  /** All of a frame, over the color of the page: nothing without room for the
    * layout. The tiles are over the board, and only the end of a game is over them. */
  def items(layout: Option[Layout], session: Session): List[Item] = {
    layout match {
      case Some(place) =>
        joined(header(place, session.game), joined(board(place), joined(tiles(place, session, 0), end(place, session))))
      case None => Nil
    }
  }

  @opaque
  def header(layout: Layout, game: Game): List[Item] = {
    val current = score(layout, layout.score, "SCORE", game.score)
    val best = score(layout, layout.best, "BEST", game.best)
    val rest = button(layout, layout.newGame, "New game")
    ghost(keepsNumber(best, rest, layout.best, game.best))
    ghost(keepsNumber(current, joined(best, rest), layout.best, game.best))
    ghost(keepsNumber(current, joined(best, rest), layout.score, game.score))
    Label(layout.title, Words("2048"), layout.unit * 7, Shade.Dark) :: joined(current, joined(best, rest))
  }.ensuring(res => countTiles(res) == BigInt(0) && isBackground(res) && hasNumber(res, layout.score, game.score) && hasNumber(res, layout.best, game.best))

  @opaque
  private def score(layout: Layout, box: Box, name: String, points: Int): List[Item] = {
    require(box.bottom <= Box.Max)
    val unit = layout.unit
    val part = box.height / 5
    Panel(box, unit / 2, Shade.Board) ::
      Label(Box(box.x, box.y, box.width, 2 * part), Words(name), unit + unit / 2, Shade.Label) ::
      Label(Box(box.x, box.y + 2 * part, box.width, 3 * part), Number(points), unit * 2 + unit / 2, Shade.Light) :: Nil
  }.ensuring(res => countTiles(res) == BigInt(0) && isBackground(res) && hasNumber(res, box, points))

  @opaque
  private def button(layout: Layout, box: Box, name: String): List[Item] = {
    Panel(box, layout.unit / 2, Shade.Button) :: Label(box, Words(name), layout.unit * 2, Shade.Light) :: Nil
  }.ensuring(res => countTiles(res) == BigInt(0) && isBackground(res) && isOrdered(res, 2))

  /** The board and its cells, as if they were all empty. */
  @opaque
  def board(layout: Layout): List[Item] = {
    Panel(layout.board, layout.unit, Shade.Board) :: cells(layout, 0)
  }.ensuring(res => countTiles(res) == BigInt(0) && isBackground(res))

  @opaque
  private def cells(layout: Layout, index: Int): List[Item] = {
    require(0 <= index && index <= Cell.Count)
    decreases(Cell.Count - index)
    if(index == Cell.Count) Nil
    else Panel(layout.tile(Cell.ofIndex(index)), layout.unit / 2, Shade.EmptyCell) :: cells(layout, index + 1)
  }.ensuring(res => countTiles(res) == BigInt(0) && isBackground(res))

  /** While the tiles slide, those are the ones before the move. */
  def isSliding(session: Session): Boolean = session.turn.isDefined && session.millis < Motion.SlideMillis

  /** The board whose tiles are shown. */
  def shown(session: Session): Board = session.turn match {
    case Some(turn) if session.millis < Motion.SlideMillis => turn.move.before
    case _ => session.game.board
  }

  /** What shows the tile of a cell: they slide first, and then the new one
    * appears, and the merged ones are a little larger for a moment. */
  @opaque
  def tile(layout: Layout, session: Session, cell: Cell): Tile = {
    require(shown(session).at(cell) != 0)
    val rank = shown(session).at(cell)
    session.turn match {
      case Some(turn) if session.millis < Motion.SlideMillis =>
        Tile(layout.moving(cell, turn.move.to(cell), Motion.slide(session.millis)), rank)
      case Some(turn) if session.millis < Motion.TotalMillis =>
        val size =
          if(cell == turn.spawned) Motion.appearing(session.millis)
          else if(turn.move.mergesInto(cell, 0)) Motion.merged(session.millis)
          else 8
        Tile(layout.scaled(cell, size), rank)
      case _ => Tile(layout.tile(cell), rank)
    }
  }.ensuring(res =>
    res.rank == shown(session).at(cell) && layout.board.contains(res.box) &&
    (!session.isAtRest || res.box == layout.tile(cell)) && (isSliding(session) || layout.isAround(cell, res.box))
  )

  /** The tiles of the cells from one on. */
  @opaque
  def tiles(layout: Layout, session: Session, index: Int): List[Item] = {
    require(0 <= index && index <= Cell.Count)
    decreases(Cell.Count - index)
    if(index == Cell.Count) Nil
    else {
      val cell = Cell.ofIndex(index)
      val rest = tiles(layout, session, index + 1)
      if(shown(session).at(cell) == 0) rest else Drawn(tile(layout, session, cell)) :: rest
    }
  }.ensuring(res => countTiles(res) == countOf(shown(session), index))

  /** What is over the board when the player won or lost. */
  @opaque
  def end(layout: Layout, session: Session): List[Item] = {
    if(!session.isAtRest || session.game.phase == Playing) Nil
    else {
      val won = session.game.phase == Won
      Veil(layout.board) ::
        Label(layout.message, Words(if(won) "You win!" else "Game over!"), layout.unit * 5, Shade.Dark) ::
        button(layout, layout.messageButton, if(won) "Keep going" else "Try again")
    }
  }.ensuring(res => countTiles(res) == BigInt(0) && isOrdered(res, 0) && isOrdered(res, 1) && res.isEmpty == (!session.isAtRest || session.game.phase == Playing))

  @opaque
  def joined(first: List[Item], second: List[Item]): List[Item] = {
    decreases(first)
    first match {
      case item :: rest => item :: joined(rest, second)
      case _ => second
    }
  }.ensuring(res => countTiles(res) == countTiles(first) + countTiles(second) &&
    (!isBackground(first) || !isBackground(second) || isBackground(res)))

  // What the proofs are about.

  @ghostOnly
  def has(items: List[Item], item: Item): Boolean = {
    decreases(items)
    items match {
      case first :: rest => first == item || has(rest, item)
      case _ => false
    }
  }

  /** Neither tiles nor what is over them. */
  @ghostOnly
  def isBackground(items: List[Item]): Boolean = {
    decreases(items)
    items match {
      case Drawn(_) :: _ => false
      case Veil(_) :: _ => false
      case _ :: rest => isBackground(rest)
      case _ => true
    }
  }

  /** Whether the background comes first (0), then the tiles (1), and then the
    * veil with what is over it (2). `stage` is where the items before were. */
  @ghostOnly
  def isOrdered(items: List[Item], stage: Int): Boolean = {
    decreases(items)
    items match {
      case Drawn(_) :: rest => stage <= 1 && isOrdered(rest, 1)
      case Veil(_) :: rest => stage <= 1 && isOrdered(rest, 2)
      case _ :: rest => stage != 1 && isOrdered(rest, stage)
      case _ => true
    }
  }

  /** How many tiles there are. */
  @ghostOnly
  def countTiles(items: List[Item]): BigInt = {
    decreases(items)
    items match {
      case Drawn(_) :: rest => BigInt(1) + countTiles(rest)
      case _ :: rest => countTiles(rest)
      case _ => BigInt(0)
    }
  }.ensuring(_ >= 0)

  /** How many tiles there are in a box. */
  @ghostOnly
  def countIn(items: List[Item], box: Box): BigInt = {
    decreases(items)
    items match {
      case Drawn(tile) :: rest if tile.box == box => BigInt(1) + countIn(rest, box)
      case _ :: rest => countIn(rest, box)
      case _ => BigInt(0)
    }
  }.ensuring(_ >= 0)

  /** How many tiles the board has, from a cell on. */
  @ghostOnly
  def countOf(board: Board, index: Int): BigInt = {
    require(0 <= index && index <= Cell.Count)
    decreases(Cell.Count - index)
    if(index == Cell.Count) BigInt(0)
    else countOf(board, index + 1) + (if(board.at(Cell.ofIndex(index)) == 0) BigInt(0) else BigInt(1))
  }

  // Proofs.

  /** Each tile of the board that is shown is drawn, with its number, and
    * nothing else is a tile. */
  @ghostOnly @opaque
  def drawsTheBoard(layout: Layout, session: Session, cell: Cell): Unit = {
    val all = tiles(layout, session, 0)
    val back = joined(all, end(layout, session))
    if(shown(session).at(cell) != 0) {
      val drawn = Drawn(tile(layout, session, cell))
      drawsTile(layout, session, cell, 0)
      keeps(all, end(layout, session), drawn)
      keeps(board(layout), back, drawn)
      keeps(header(layout, session.game), joined(board(layout), back), drawn)
    }
  }.ensuring { _ =>
    val drawn = items(Some(layout), session)
    countTiles(drawn) == countOf(shown(session), 0) &&
    (shown(session).at(cell) == 0 || has(drawn, Drawn(tile(layout, session, cell))))
  }

  /** Nothing covers a tile but the end of the game. */
  @ghostOnly @opaque
  def drawsInOrder(layout: Layout, session: Session): Unit = {
    val back = joined(tiles(layout, session, 0), end(layout, session))
    tilesInOrder(layout, session, 0, 0)
    backgroundFirst(board(layout), back)
    backgroundFirst(header(layout, session.game), joined(board(layout), back))
  }.ensuring(_ => isOrdered(items(Some(layout), session), 0))

  @ghostOnly @opaque
  def tilesInOrder(layout: Layout, session: Session, index: Int, stage: Int): Unit = {
    require(0 <= index && index <= Cell.Count && 0 <= stage && stage <= 1)
    decreases(Cell.Count - index)
    unfold(tiles(layout, session, index))
    unfold(joined(tiles(layout, session, index), end(layout, session)))
    if(index < Cell.Count) tilesInOrder(layout, session, index + 1, if(shown(session).at(Cell.ofIndex(index)) == 0) stage else 1)
  }.ensuring(_ => isOrdered(joined(tiles(layout, session, index), end(layout, session)), stage))

  @ghostOnly @opaque
  def backgroundFirst(first: List[Item], second: List[Item]): Unit = {
    require(isBackground(first) && isOrdered(second, 0))
    decreases(first)
    unfold(joined(first, second))
    first match {
      case _ :: rest => backgroundFirst(rest, second)
      case _ => ()
    }
  }.ensuring(_ => isOrdered(joined(first, second), 0))

  /** At rest, there is one tile at the place of each cell that has one, and none at the others. */
  @ghostOnly @opaque
  def oneTileInEachCell(layout: Layout, session: Session, cell: Cell, index: Int): Unit = {
    require(session.isAtRest && 0 <= index && index <= Cell.Count)
    decreases(Cell.Count - index)
    unfold(tiles(layout, session, index))
    if(index < Cell.Count) {
      oneTileInEachCell(layout, session, cell, index + 1)
      val other = Cell.ofIndex(index)
      if(other != cell) {
        Layout.tilesAreApart(layout, other, cell)
        unfold(layout.pixels(8))
        assert(layout.tile(other) != layout.tile(cell))
      }
    }
  }.ensuring(_ => countIn(tiles(layout, session, index), layout.tile(cell)) ==
    (if(cell.index >= index && session.game.board.at(cell) != 0) BigInt(1) else BigInt(0)))

  /** The score and the best one are drawn in their boxes. */
  @ghostOnly @opaque
  def drawsTheScores(layout: Layout, session: Session): Unit = {
    val rest = joined(board(layout), joined(tiles(layout, session, 0), end(layout, session)))
    keepsNumber(header(layout, session.game), rest, layout.score, session.game.score)
    keepsNumber(header(layout, session.game), rest, layout.best, session.game.best)
  }.ensuring { _ =>
    val drawn = items(Some(layout), session)
    hasNumber(drawn, layout.score, session.game.score) && hasNumber(drawn, layout.best, session.game.best)
  }

  /** Whether a number is written inside a box. */
  @ghostOnly
  def hasNumber(items: List[Item], box: Box, number: Int): Boolean = {
    decreases(items)
    items match {
      case Label(place, Number(written), _, _) :: rest => (box.contains(place) && written == number) || hasNumber(rest, box, number)
      case _ :: rest => hasNumber(rest, box, number)
      case _ => false
    }
  }

  @ghostOnly @opaque
  def drawsTile(layout: Layout, session: Session, cell: Cell, index: Int): Unit = {
    require(0 <= index && index <= cell.index && shown(session).at(cell) != 0)
    decreases(Cell.Count - index)
    unfold(tiles(layout, session, index))
    if(index < cell.index) drawsTile(layout, session, cell, index + 1)
  }.ensuring(_ => has(tiles(layout, session, index), Drawn(tile(layout, session, cell))))

  @ghostOnly @opaque
  def keeps(first: List[Item], second: List[Item], item: Item): Unit = {
    require(has(first, item) || has(second, item))
    decreases(first)
    unfold(joined(first, second))
    first match {
      case head :: rest if head != item || !has(first, item) => keeps(rest, second, item)
      case _ => ()
    }
  }.ensuring(_ => has(joined(first, second), item))

  @ghostOnly @opaque
  def keepsNumber(first: List[Item], second: List[Item], box: Box, number: Int): Unit = {
    require(hasNumber(first, box, number) || hasNumber(second, box, number))
    decreases(first)
    unfold(joined(first, second))
    first match {
      case _ :: rest if hasNumber(rest, box, number) || hasNumber(second, box, number) => keepsNumber(rest, second, box, number)
      case _ => ()
    }
  }.ensuring(_ => hasNumber(joined(first, second), box, number))
}
