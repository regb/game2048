package game2048

import _root_.sgl.Insets

import stainless.annotation.{ghost => ghostOnly, opaque}
import stainless.covcollection._
import stainless.lang.{decreases, ghost, unfold}
import stainless.lang.StaticChecks._

// Where everything is on the screen, without drawing it: verified with
// Stainless. All of it is in whole pixels, and in multiples of one unit.

/** A rectangle, in pixels. */
final case class Box(x: Int, y: Int, width: Int, height: Int) {
  require(0 <= x && x <= Box.Max && 0 <= y && y <= Box.Max && 0 <= width && width <= Box.Max && 0 <= height && height <= Box.Max)

  def right: Int = x + width
  def bottom: Int = y + height

  def contains(other: Box): Boolean =
    x <= other.x && other.right <= right && y <= other.y && other.bottom <= bottom

  /** Whether they share no pixel. */
  def isApartFrom(other: Box): Boolean =
    right <= other.x || other.right <= x || bottom <= other.y || other.bottom <= y

  /** Whether a pixel, such as one that was touched, is inside. */
  def has(px: Int, py: Int): Boolean = x <= px && px < right && y <= py && py < bottom
}

object Box {
  final val Max = 4194304
}

/** A rectangle in units of the layout: from its top left corner. */
final case class Area(x: Int, y: Int, width: Int, height: Int) {
  require(0 <= x && x <= Area.Max && 0 <= y && y <= Area.Max && 0 <= width && width <= Area.Max && 0 <= height && height <= Area.Max)

  def right: Int = x + width
  def bottom: Int = y + height

  def contains(other: Area): Boolean =
    x <= other.x && other.right <= right && y <= other.y && other.bottom <= bottom

  def isApartFrom(other: Area): Boolean =
    right <= other.x || other.right <= x || bottom <= other.y || other.bottom <= y
}

/** The places of the game, in units: the title, the two scores and the button
  * in the header, and the board below. A gap between two tiles is one unit, and
  * a tile is 8. */
object Area {
  final val Max = 49

  /** All of it, with its margins. */
  final val All = Area(0, 0, 39, 49)
  final val Title = Area(1, 1, 15, 9)
  final val Score = Area(17, 1, 10, 5)
  final val Best = Area(28, 1, 10, 5)
  final val NewGame = Area(17, 7, 21, 3)
  final val Board = Area(1, 11, 37, 37)
  /** What is shown over the board at the end of a game. */
  final val Message = Area(3, 16, 33, 12)
  final val MessageButton = Area(10, 31, 19, 6)

  def tile(cell: Cell): Area = {
    Area(2 + 9 * cell.col, 12 + 9 * cell.row, 8, 8)
  }.ensuring(res => Board.contains(res))

  // Proofs.

  /** Nothing covers anything else. */
  @ghostOnly @opaque
  def nothingOverlaps(): Unit = {
  }.ensuring(_ =>
    All.contains(Title) && All.contains(Score) && All.contains(Best) && All.contains(NewGame) && All.contains(Board) &&
    Title.isApartFrom(Score) && Title.isApartFrom(Best) && Title.isApartFrom(NewGame) && Title.isApartFrom(Board) &&
    Score.isApartFrom(Best) && Score.isApartFrom(NewGame) && Score.isApartFrom(Board) &&
    Best.isApartFrom(NewGame) && Best.isApartFrom(Board) && NewGame.isApartFrom(Board) &&
    Board.contains(Message) && Board.contains(MessageButton) && Message.isApartFrom(MessageButton)
  )

  @ghostOnly @opaque
  def tilesAreApart(a: Cell, b: Cell): Unit = {
    require(a != b)
  }.ensuring(_ => tile(a).isApartFrom(tile(b)))
}

/** The places of the game in the window: `unit` is how many pixels a unit is. */
final case class Layout(left: Int, top: Int, unit: Int) {
  require(0 <= left && left <= Layout.MaxPixels && 0 <= top && top <= Layout.MaxPixels && 1 <= unit && unit <= Layout.MaxUnit)

  @opaque
  def pixels(units: Int): Int = {
    require(0 <= units && units <= 2 * Area.Max)
    units * unit
  }.ensuring(res => 0 <= res && res <= 2634828 && (units > Area.Max || res <= 1317414) && (units > Layout.Columns || res <= Layout.MaxPixels))

  @opaque
  def place(area: Area): Box = {
    Box(left + pixels(area.x), top + pixels(area.y), pixels(area.width), pixels(area.height))
  }.ensuring(res =>
    res.x == left + pixels(area.x) && res.y == top + pixels(area.y) &&
    res.width == pixels(area.width) && res.height == pixels(area.height) &&
    res.right <= Box.Max && res.bottom <= Box.Max
  )

  def all: Box = place(Area.All)
  def title: Box = place(Area.Title)
  def score: Box = place(Area.Score)
  def best: Box = place(Area.Best)
  def newGame: Box = place(Area.NewGame)
  def board: Box = place(Area.Board)
  def message: Box = place(Area.Message)
  def messageButton: Box = place(Area.MessageButton)

  def tileSize: Int = pixels(8)

  /** The place of a cell of the board. */
  @opaque
  def tile(cell: Cell): Box = {
    ghost(Layout.containsInPixels(this, Area.Board, Area.tile(cell)))
    place(Area.tile(cell))
  }.ensuring(res => board.contains(res) && res.width == tileSize && res.height == tileSize && res == place(Area.tile(cell)))

  /** The place of a tile on its way from a cell to another one. `progress`
    * goes from 0 to `Motion.End`. */
  @opaque
  def moving(from: Cell, to: Cell, progress: Int): Box = {
    require(0 <= progress && progress <= Motion.End)
    val a = tile(from)
    val b = tile(to)
    Box(Motion.between(a.x, b.x, progress), Motion.between(a.y, b.y, progress), tileSize, tileSize)
  }.ensuring(res =>
    board.contains(res) && res.width == tileSize && res.height == tileSize &&
    (progress != 0 || res == tile(from)) && (progress != Motion.End || res == tile(to))
  )

  /** A tile that is larger for a moment, up to half of the gaps around its cell. */
  @opaque
  def larger(cell: Cell): Box = {
    ghost(Layout.gapsAround(this, cell))
    val place = tile(cell)
    val more = (unit + 1) / 2
    Box(place.x - more, place.y - more, tileSize + 2 * more, tileSize + 2 * more)
  }.ensuring(res => board.contains(res) && res.width == res.height && isAround(cell, res))

  /** A tile that is smaller while it appears. */
  @opaque
  def smaller(cell: Cell, size: Int): Box = {
    require(0 <= size && size < 8)
    val place = tile(cell)
    val less = Motion.part(tileSize / 2, 8 * (8 - size))
    Box(place.x + less, place.y + less, tileSize - 2 * less, tileSize - 2 * less)
  }.ensuring(res => tile(cell).contains(res) && res.width == res.height)

  /** Whether a box takes at most half of the gaps around a cell. */
  def isAround(cell: Cell, box: Box): Boolean = {
    val place = tile(cell)
    place.x - unit / 2 <= box.x && box.right <= place.right + unit / 2 &&
    place.y - unit / 2 <= box.y && box.bottom <= place.bottom + unit / 2
  }

  /** A tile that appears or merged: `size` is how large it is, in eighths of
    * its cell. It can be a little larger, and still leaves the other cells alone. */
  @opaque
  def scaled(cell: Cell, size: Int): Box = {
    require(0 <= size && size <= Motion.Largest)
    if(size == 8) tile(cell) else if(size > 8) larger(cell) else smaller(cell, size)
  }.ensuring(res => board.contains(res) && res.width == res.height && (size != 8 || res == tile(cell)) && isAround(cell, res))
}

object Layout {
  /** The largest window, in pixels: far beyond any screen. */
  final val MaxPixels = 1048576
  final val Columns = 39 // of Area.All
  final val Rows = 49
  final val MaxUnit = 26886

  /** The largest layout in the safe area of the window, centered, or None
    * where there is no room for one. */
  def fit(width: Int, height: Int, safeArea: Insets): Option[Layout] = {
    if(!isValid(width, height, safeArea)) None
    else {
      val w = width - safeArea.left - safeArea.right
      val h = height - safeArea.top - safeArea.bottom
      val byWidth = unitsIn(w, false)
      val byHeight = unitsIn(h, true)
      val unit = if(byWidth < byHeight) byWidth else byHeight
      if(unit < 1) None
      else {
        val layout = Layout(centered(safeArea.left, w, Columns * unit), centered(safeArea.top, h, Rows * unit), unit)
        ghost(unfold(layout.pixels(Columns)))
        ghost(unfold(layout.pixels(Rows)))
        ghost(unfold(layout.pixels(0)))
        Some(layout)
      }
    }
  }.ensuring(_ match {
    case Some(layout) =>
      safeArea.left <= layout.all.x && layout.all.right <= width - safeArea.right &&
      safeArea.top <= layout.all.y && layout.all.bottom <= height - safeArea.bottom &&
      // No larger one fits
      (width - safeArea.left - safeArea.right < Columns * (layout.unit + 1) ||
        height - safeArea.top - safeArea.bottom < Rows * (layout.unit + 1))
    case None =>
      !isValid(width, height, safeArea) ||
      width - safeArea.left - safeArea.right < Columns || height - safeArea.top - safeArea.bottom < Rows
  })

  /** How many times the layout's width, or height, fits in some pixels. */
  @opaque
  private def unitsIn(pixels: Int, vertical: Boolean): Int = {
    require(0 <= pixels && pixels <= MaxPixels)
    if(vertical) pixels / Rows else pixels / Columns
  }.ensuring(res =>
    0 <= res && res <= MaxUnit &&
    (if(vertical) res * Rows <= pixels && pixels < Rows * (res + 1) else res * Columns <= pixels && pixels < Columns * (res + 1))
  )

  @opaque
  private def centered(start: Int, available: Int, used: Int): Int = {
    require(0 <= start && start <= MaxPixels && 0 <= available && available <= MaxPixels && 0 <= used && used <= available)
    start + (available - used) / 2
  }.ensuring(res => start <= res && res + used <= start + available)

  /** The size of the text of a tile: larger with fewer digits. */
  @opaque
  def textSize(height: Int, rank: Int): Int = {
    require(0 <= height && height <= MaxPixels)
    if(rank <= 6) height / 2 else if(rank <= 9) height * 7 / 16 else if(rank <= 13) height * 11 / 32 else height * 9 / 32
  }.ensuring(res => 0 <= res && res <= height)

  def isValid(width: Int, height: Int, safeArea: Insets): Boolean =
    0 <= width && width <= MaxPixels && 0 <= height && height <= MaxPixels &&
    0 <= safeArea.left && safeArea.left <= width && 0 <= safeArea.right && safeArea.right <= width - safeArea.left &&
    0 <= safeArea.top && safeArea.top <= height && 0 <= safeArea.bottom && safeArea.bottom <= height - safeArea.top

  // Proofs.

  @ghostOnly @opaque
  def pixelsAdd(layout: Layout, a: Int, b: Int): Unit = {
    require(0 <= a && a <= Area.Max && 0 <= b && b <= Area.Max)
    unfold(layout.pixels(a))
    unfold(layout.pixels(b))
    unfold(layout.pixels(a + b))
  }.ensuring(_ => layout.pixels(a + b) == layout.pixels(a) + layout.pixels(b))

  @ghostOnly @opaque
  def oneMore(layout: Layout, units: Int): Unit = {
    require(0 <= units && units < 2 * Area.Max)
    unfold(layout.pixels(units))
    unfold(layout.pixels(units + 1))
  }.ensuring(_ => layout.pixels(units + 1) == layout.pixels(units) + layout.unit)

  @ghostOnly @opaque
  def pixelsKeepOrder(layout: Layout, a: Int, b: Int): Unit = {
    require(0 <= a && a <= b && b <= 2 * Area.Max)
    decreases(b - a)
    if(a < b) {
      pixelsKeepOrder(layout, a, b - 1)
      oneMore(layout, b - 1)
    }
  }.ensuring(_ => layout.pixels(a) <= layout.pixels(b))

  @ghostOnly @opaque
  def edges(layout: Layout, area: Area): Unit = {
    pixelsAdd(layout, area.x, area.width)
    pixelsAdd(layout, area.y, area.height)
  }.ensuring { _ =>
    val box = layout.place(area)
    box.x == layout.left + layout.pixels(area.x) && box.right == layout.left + layout.pixels(area.right) &&
    box.y == layout.top + layout.pixels(area.y) && box.bottom == layout.top + layout.pixels(area.bottom)
  }

  /** What is inside an area in units is inside it in pixels. */
  @ghostOnly @opaque
  def containsInPixels(layout: Layout, outer: Area, inner: Area): Unit = {
    require(outer.contains(inner))
    edges(layout, outer)
    edges(layout, inner)
    pixelsKeepOrder(layout, outer.x, inner.x)
    pixelsKeepOrder(layout, inner.right, outer.right)
    pixelsKeepOrder(layout, outer.y, inner.y)
    pixelsKeepOrder(layout, inner.bottom, outer.bottom)
  }.ensuring(_ => layout.place(outer).contains(layout.place(inner)))

  /** What is apart in units is apart in pixels. */
  @ghostOnly @opaque
  def apartInPixels(layout: Layout, a: Area, b: Area): Unit = {
    require(a.isApartFrom(b))
    edges(layout, a)
    edges(layout, b)
    if(a.right <= b.x) pixelsKeepOrder(layout, a.right, b.x)
    else if(b.right <= a.x) pixelsKeepOrder(layout, b.right, a.x)
    else if(a.bottom <= b.y) pixelsKeepOrder(layout, a.bottom, b.y)
    else pixelsKeepOrder(layout, b.bottom, a.y)
  }.ensuring(_ => layout.place(a).isApartFrom(layout.place(b)))

  /** There is a unit of the board on each side of a cell. */
  @ghostOnly @opaque
  def gapsAround(layout: Layout, cell: Cell): Unit = {
    val area = Area.tile(cell)
    edges(layout, area)
    edges(layout, Area.Board)
    unfold(layout.pixels(1))
    pixelsAdd(layout, area.x - 1, 1)
    pixelsAdd(layout, area.y - 1, 1)
    pixelsAdd(layout, area.right, 1)
    pixelsAdd(layout, area.bottom, 1)
    pixelsKeepOrder(layout, Area.Board.x, area.x - 1)
    pixelsKeepOrder(layout, Area.Board.y, area.y - 1)
    pixelsKeepOrder(layout, area.right + 1, Area.Board.right)
    pixelsKeepOrder(layout, area.bottom + 1, Area.Board.bottom)
  }.ensuring { _ =>
    val tile = layout.tile(cell)
    val board = layout.board
    board.x <= tile.x - layout.unit && tile.right + layout.unit <= board.right &&
    board.y <= tile.y - layout.unit && tile.bottom + layout.unit <= board.bottom
  }

  /** The tiles of two cells never touch. */
  @ghostOnly @opaque
  def tilesAreApart(layout: Layout, a: Cell, b: Cell): Unit = {
    require(a != b)
    Area.tilesAreApart(a, b)
    apartInPixels(layout, Area.tile(a), Area.tile(b))
  }.ensuring(_ => layout.tile(a).isApartFrom(layout.tile(b)))

  /** A move to the left goes to the left of the screen, and so on: y goes down. */
  @ghostOnly @opaque
  def slidesOnScreen(layout: Layout, board: Board, direction: Direction, cell: Cell): Unit = {
    require(board.at(cell) != 0)
    Move.goesInDirection(board, direction, cell)
    val from = Area.tile(cell)
    val to = Area.tile(board.slid(direction).to(cell))
    if(to.x <= from.x) pixelsKeepOrder(layout, to.x, from.x) else pixelsKeepOrder(layout, from.x, to.x)
    if(to.y <= from.y) pixelsKeepOrder(layout, to.y, from.y) else pixelsKeepOrder(layout, from.y, to.y)
  }.ensuring { _ =>
    val from = layout.tile(cell)
    val to = layout.tile(board.slid(direction).to(cell))
    direction match {
      case Left => to.x <= from.x && to.y == from.y
      case Right => to.x >= from.x && to.y == from.y
      case Up => to.y <= from.y && to.x == from.x
      case Down => to.y >= from.y && to.x == from.x
    }
  }
}

/** How things move. Time is in milliseconds. */
object Motion {
  /** The progress at the end of a movement. */
  final val End = 64
  final val SlideMillis = 110
  final val PopMillis = 110
  final val TotalMillis = 220
  /** The largest that a tile gets, in eighths of its cell. */
  final val Largest = 9

  /** From `a` to `b`, without going past them. */
  @opaque
  def between(a: Int, b: Int, progress: Int): Int = {
    require(0 <= a && a <= 4194304 && 0 <= b && b <= 4194304 && 0 <= progress && progress <= End)
    if(a <= b) a + part(b - a, progress) else a - part(a - b, progress)
  }.ensuring(res =>
    (if(a <= b) a <= res && res <= b else b <= res && res <= a) &&
    (progress != 0 || res == a) && (progress != End || res == b)
  )

  @opaque
  def part(distance: Int, progress: Int): Int = {
    require(0 <= distance && distance <= 4194304 && 0 <= progress && progress <= End)
    distance * progress / End
  }.ensuring(res => 0 <= res && res <= distance && (progress != 0 || res == 0) && (progress != End || res == distance))

  /** How far the tiles have slid: fast at first, and then slower. */
  def slide(millis: Int): Int = {
    require(0 <= millis)
    if(millis >= SlideMillis) End
    else {
      val left = SlideMillis - millis
      End - left * left * End / (SlideMillis * SlideMillis)
    }
  }.ensuring(res => 0 <= res && res <= End)

  /** The size of a tile that appears, in eighths. */
  def appearing(millis: Int): Int = {
    require(0 <= millis)
    if(millis <= SlideMillis) 0
    else if(millis >= TotalMillis) 8
    else (millis - SlideMillis) * 8 / PopMillis
  }.ensuring(res => 0 <= res && res <= 8)

  /** The size of a tile that just merged, in eighths. */
  def merged(millis: Int): Int = {
    if(millis > SlideMillis && millis < TotalMillis) Largest else 8
  }.ensuring(res => 8 <= res && res <= Largest)
}

/** What the player does with a finger or the mouse. */
object Gesture {
  /** The direction of a swipe, or None if it is too short to tell. */
  def swipe(fromX: Int, fromY: Int, toX: Int, toY: Int, shortest: Int): Option[Direction] = {
    require(shortest > 0)
    val dx = toX.toLong - fromX.toLong
    val dy = toY.toLong - fromY.toLong
    val across = if(dx < 0) -dx else dx
    val along = if(dy < 0) -dy else dy
    if(across < shortest && along < shortest) None
    else if(across >= along) Some(if(dx < 0) Left else Right)
    else Some(if(dy < 0) Up else Down)
  }.ensuring(_ match {
    case Some(direction) =>
      // Long enough, and mostly in that direction
      val dx = toX.toLong - fromX.toLong
      val dy = toY.toLong - fromY.toLong
      direction match {
        case Left => -dx >= shortest && -dx >= dy && -dx >= -dy
        case Right => dx >= shortest && dx >= dy && dx >= -dy
        case Up => -dy >= shortest && -dy > dx && -dy > -dx
        case Down => dy >= shortest && dy > dx && dy > -dx
      }
    case None =>
      val dx = toX.toLong - fromX.toLong
      val dy = toY.toLong - fromY.toLong
      -shortest < dx && dx < shortest && -shortest < dy && dy < shortest
  })
}

/** A color, each part from 0 to 255. */
final case class Shade(red: Int, green: Int, blue: Int) {
  require(0 <= red && red <= 255 && 0 <= green && green <= 255 && 0 <= blue && blue <= 255)

  /** How bright it looks, from 0 to 255000. */
  def brightness: Int = 299 * red + 587 * green + 114 * blue

  /** Whether a text of this color can be read on the other one. */
  def isReadableOn(other: Shade): Boolean = {
    val difference = brightness - other.brightness
    difference >= 50000 || difference <= -50000
  }
}

object Shade {
  final val Page = Shade(250, 248, 239)
  final val Board = Shade(187, 173, 160)
  final val EmptyCell = Shade(205, 193, 180)
  final val Dark = Shade(119, 110, 101)
  final val Light = Shade(249, 246, 242)
  final val Label = Shade(238, 228, 218)
  final val Button = Shade(143, 122, 102)

  def tile(rank: Int): Shade = {
    require(1 <= rank && rank <= Rank.Max)
    rank match {
      case 1 => Shade(238, 228, 218)
      case 2 => Shade(237, 224, 200)
      case 3 => Shade(242, 177, 121)
      case 4 => Shade(245, 149, 99)
      case 5 => Shade(246, 124, 95)
      case 6 => Shade(246, 94, 59)
      case 7 => Shade(237, 207, 114)
      case 8 => Shade(237, 204, 97)
      case 9 => Shade(237, 200, 80)
      case 10 => Shade(237, 197, 63)
      case 11 => Shade(237, 194, 46)
      case 12 => Shade(94, 218, 146)
      case 13 => Shade(36, 187, 100)
      case 14 => Shade(35, 140, 81)
      case 15 => Shade(113, 180, 213)
      case 16 => Shade(93, 160, 226)
      case _ => Shade(0, 124, 190)
    }
  }

  def tileText(rank: Int): Shade = {
    require(1 <= rank && rank <= Rank.Max)
    if(rank <= 2 || (7 <= rank && rank <= 11)) Dark else Light
  }.ensuring(res => res.isReadableOn(tile(rank)))

  /** Two different tiles never look the same. */
  @ghostOnly @opaque
  def tilesDiffer(a: Int, b: Int): Unit = {
    require(1 <= a && a <= Rank.Max && 1 <= b && b <= Rank.Max && a != b)
  }.ensuring(_ => tile(a) != tile(b))

  @ghostOnly @opaque
  def textsAreReadable(): Unit = {
  }.ensuring(_ => Dark.isReadableOn(Page) && Light.isReadableOn(Button) && Light.isReadableOn(Board) && Label.isReadableOn(Board))
}
