package game2048

import _root_.sgl._

import stainless.annotation.{extern, pure}
import stainless.covcollection._
import stainless.lang.decreases
import stainless.lang.StaticChecks._

/** Draws the game. Verified with Stainless, against the contracts of SGL's
  * providers: every tile is on the board, and every text in its box. */
trait View {
  this: CanvasProvider & WindowProvider & SystemProvider =>

  import Graphics._

  /** Where everything is in the window of this frame, or None without room for it. */
  def currentLayout: Option[Layout] = Layout.fit(Window.width, Window.height, Window.safeArea)

  /** Draws a whole frame. It has no precondition: any session can be drawn. */
  def drawFrame(canvas: Canvas, session: Session): Unit = {
    canvas.drawRect(0f, 0f, Window.width.toFloat, Window.height.toFloat, paint(Shade.Page))
    currentLayout match {
      case Some(layout) =>
        drawHeader(canvas, layout, session.game)
        drawBoard(canvas, layout)
        session.turn match {
          case Some(turn) if session.millis < Motion.TotalMillis =>
            drawTurn(canvas, layout, turn, session.millis)
          case _ => drawTiles(canvas, layout, session.game.board, 0)
        }
        if(session.isAtRest) drawEnd(canvas, layout, session.game)
      case None => ()
    }
  }

  private def paint(shade: Shade): Paint = defaultPaint.withColor(Color.rgb(shade.red, shade.green, shade.blue))

  // Trusted: Stainless has no text of a number.
  @extern @pure
  private def digits(number: Int): String = number.toString

  private def drawHeader(canvas: Canvas, layout: Layout, game: Game): Unit = {
    write(canvas, layout.title, "2048", layout.unit * 7, Shade.Dark)
    drawScore(canvas, layout, layout.score, "SCORE", game.score)
    drawScore(canvas, layout, layout.best, "BEST", game.best)
    drawButton(canvas, layout, layout.newGame, "New game")
  }

  private def drawScore(canvas: Canvas, layout: Layout, box: Box, name: String, score: Int): Unit = {
    require(box.bottom <= Box.Max)
    fill(canvas, box, layout.unit / 2, Shade.Board)
    val part = box.height / 5
    write(canvas, Box(box.x, box.y, box.width, 2 * part), name, layout.unit + layout.unit / 2, Shade.Label)
    write(canvas, Box(box.x, box.y + 2 * part, box.width, 3 * part), digits(score), layout.unit * 2 + layout.unit / 2, Shade.Light)
  }

  private def drawButton(canvas: Canvas, layout: Layout, box: Box, name: String): Unit = {
    fill(canvas, box, layout.unit / 2, Shade.Button)
    write(canvas, box, name, layout.unit * 2, Shade.Light)
  }

  private def drawBoard(canvas: Canvas, layout: Layout): Unit = {
    fill(canvas, layout.board, layout.unit, Shade.Board)
    drawCells(canvas, layout, 0)
  }

  /** The empty cells, from one on. */
  private def drawCells(canvas: Canvas, layout: Layout, index: Int): Unit = {
    require(0 <= index && index <= Cell.Count)
    decreases(Cell.Count - index)
    if(index < Cell.Count) {
      fill(canvas, layout.tile(Cell.ofIndex(index)), layout.unit / 2, Shade.EmptyCell)
      drawCells(canvas, layout, index + 1)
    }
  }

  /** The tiles of a board that does not move, from a cell on. */
  private def drawTiles(canvas: Canvas, layout: Layout, board: Board, index: Int): Unit = {
    require(0 <= index && index <= Cell.Count)
    decreases(Cell.Count - index)
    if(index < Cell.Count) {
      val cell = Cell.ofIndex(index)
      val rank = board.at(cell)
      if(rank != 0) drawTile(canvas, layout, layout.tile(cell), rank)
      drawTiles(canvas, layout, board, index + 1)
    }
  }

  /** The tiles slide, and then the new one and the merged ones appear. */
  private def drawTurn(canvas: Canvas, layout: Layout, turn: Turn, millis: Int): Unit = {
    require(millis >= 0)
    if(millis < Motion.SlideMillis) drawSliding(canvas, layout, turn.move, Motion.slide(millis), 0)
    else {
      drawArrived(canvas, layout, turn, millis, 0)
      drawMerged(canvas, layout, turn, millis, 0)
    }
  }

  private def drawSliding(canvas: Canvas, layout: Layout, move: Move, progress: Int, index: Int): Unit = {
    require(0 <= index && index <= Cell.Count && 0 <= progress && progress <= Motion.End)
    decreases(Cell.Count - index)
    if(index < Cell.Count) {
      val cell = Cell.ofIndex(index)
      val rank = move.before.at(cell)
      if(rank != 0) drawTile(canvas, layout, layout.moving(cell, move.to(cell), progress), rank)
      drawSliding(canvas, layout, move, progress, index + 1)
    }
  }

  private def drawArrived(canvas: Canvas, layout: Layout, turn: Turn, millis: Int, index: Int): Unit = {
    require(0 <= index && index <= Cell.Count && millis >= 0)
    decreases(Cell.Count - index)
    if(index < Cell.Count) {
      val cell = Cell.ofIndex(index)
      val rank = turn.after.board.at(cell)
      if(rank != 0) {
        if(cell == turn.spawned) drawTile(canvas, layout, layout.scaled(cell, Motion.appearing(millis)), rank)
        else drawTile(canvas, layout, layout.tile(cell), rank)
      }
      drawArrived(canvas, layout, turn, millis, index + 1)
    }
  }

  /** The tiles that merged are a little larger for a moment, over the others. */
  private def drawMerged(canvas: Canvas, layout: Layout, turn: Turn, millis: Int, index: Int): Unit = {
    require(0 <= index && index <= Cell.Count && millis >= 0)
    decreases(Cell.Count - index)
    if(index < Cell.Count) {
      val cell = Cell.ofIndex(index)
      if(turn.move.merges(cell)) {
        val to = turn.move.to(cell)
        val rank = turn.move.after.at(to)
        if(rank != 0) drawTile(canvas, layout, layout.scaled(to, Motion.merged(millis)), rank)
      }
      drawMerged(canvas, layout, turn, millis, index + 1)
    }
  }

  private def drawTile(canvas: Canvas, layout: Layout, box: Box, rank: Int): Unit = {
    require(1 <= rank && rank <= Rank.Max && layout.board.contains(box))
    fill(canvas, box, box.width / 16, Shade.tile(rank))
    val size = Layout.textSize(box.height, rank)
    if(size > 0) write(canvas, box, digits(Rank.points(rank)), size, Shade.tileText(rank))
  }

  /** What is over the board when the player won or lost. */
  private def drawEnd(canvas: Canvas, layout: Layout, game: Game): Unit = {
    game.phase match {
      case Playing => ()
      case phase =>
        canvas.drawRect(
          layout.board.x.toFloat, layout.board.y.toFloat, layout.board.width.toFloat, layout.board.height.toFloat,
          defaultPaint.withColor(Color.rgba(Shade.Page.red, Shade.Page.green, Shade.Page.blue, 190))
        )
        val won = phase == Won
        write(canvas, layout.message, if(won) "You win!" else "Game over!", layout.unit * 5, Shade.Dark)
        drawButton(canvas, layout, layout.messageButton, if(won) "Keep going" else "Try again")
    }
  }

  /** A circle around a point. */
  private def drawCorner(canvas: Canvas, x: Int, y: Int, size: Int, paint: Paint): Unit = {
    require(size >= 0)
    canvas.drawOval(x.toFloat, y.toFloat, size.toFloat, size.toFloat, paint)
  }

  /** A rectangle with round corners. */
  private def fill(canvas: Canvas, box: Box, corner: Int, shade: Shade): Unit = {
    require(corner >= 0)
    val color = paint(shade)
    val half = if(box.width < box.height) box.width / 2 else box.height / 2
    val radius = if(corner < half) corner else half
    val d = 2 * radius
    canvas.drawRect((box.x + radius).toFloat, box.y.toFloat, (box.width - d).toFloat, box.height.toFloat, color)
    canvas.drawRect(box.x.toFloat, (box.y + radius).toFloat, box.width.toFloat, (box.height - d).toFloat, color)
    if(radius > 0) {
      drawCorner(canvas, box.x + radius, box.y + radius, d, color)
      drawCorner(canvas, box.right - radius, box.y + radius, d, color)
      drawCorner(canvas, box.x + radius, box.bottom - radius, d, color)
      drawCorner(canvas, box.right - radius, box.bottom - radius, d, color)
    }
  }

  /** Writes a text in the middle of a box, as large as `size` if it fits. */
  private def write(canvas: Canvas, box: Box, text: String, size: Int, shade: Shade): Unit = {
    require(0 < size && size <= Layout.MaxPixels)
    if(box.width > 0) fitting(canvas, box, text, size, shade) match {
      case Some(layout) =>
        val x = box.x + (box.width - layout.width) / 2
        val y = box.y + (box.height - layout.height) / 2
        assert(box.contains(Box(x, y, layout.width, layout.height)))
        canvas.drawText(layout, x.toFloat, y.toFloat)
      case None => ()
    }
  }

  /** The text in the largest size that fits in the box, on one line, or None if none does. */
  private def fitting(canvas: Canvas, box: Box, text: String, size: Int, shade: Shade): Option[TextLayout] = {
    require(box.width > 0 && 0 < size && size <= Layout.MaxPixels)
    decreases(size)
    val base = paint(shade)
    val layout = canvas.renderText(text, Layout.MaxPixels, base.withFont(Font.DefaultBold.withSize(size)))
    if(layout.width <= box.width && layout.height <= box.height) Some(layout)
    else if(size > 1) fitting(canvas, box, text, size * 7 / 8, shade)
    else None
  }.ensuring(_ match {
    case Some(layout) => layout.width <= box.width && layout.height <= box.height
    case None => true
  })
}
