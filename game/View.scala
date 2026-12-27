package game2048

import _root_.sgl._

import stainless.annotation.{extern, pure}
import stainless.covcollection._
import stainless.lang.decreases
import stainless.lang.StaticChecks._

/** Draws the list of `Scene`. Verified with Stainless, against the contracts of
  * SGL's providers: each call is valid, and every text is in its box. */
trait View {
  this: CanvasProvider & WindowProvider & SystemProvider =>

  import Graphics._

  /** Where everything is in the window of this frame, or None without room for it. */
  def currentLayout: Option[Layout] = Layout.fit(Window.width, Window.height, Window.safeArea)

  /** Draws a whole frame. It has no precondition: any session can be drawn. */
  def drawFrame(canvas: Canvas, session: Session): Unit = {
    canvas.drawRect(0f, 0f, Window.width.toFloat, Window.height.toFloat, paint(Shade.Page))
    drawItems(canvas, Scene.items(currentLayout, session))
  }

  private def paint(shade: Shade): Paint = defaultPaint.withColor(Color.rgb(shade.red, shade.green, shade.blue))

  // Trusted: Stainless has no text of a number.
  @extern @pure
  private def digits(number: Int): String = number.toString

  /** Each of them, over the ones before it. */
  private def drawItems(canvas: Canvas, items: List[Item]): Unit = {
    decreases(items)
    items match {
      case item :: rest =>
        drawItem(canvas, item)
        drawItems(canvas, rest)
      case _ => ()
    }
  }

  private def drawItem(canvas: Canvas, item: Item): Unit = item match {
    case Panel(box, corner, shade) => fill(canvas, box, corner, shade)
    case Label(box, text, size, shade) => write(canvas, box, textOf(text), size, shade)
    case Drawn(tile) => drawTile(canvas, tile)
    case Veil(box) =>
      canvas.drawRect(
        box.x.toFloat, box.y.toFloat, box.width.toFloat, box.height.toFloat,
        defaultPaint.withColor(Color.rgba(Shade.Page.red, Shade.Page.green, Shade.Page.blue, 190))
      )
  }

  private def textOf(text: Text): String = text match {
    case Words(words) => words
    case Number(number) => digits(number)
  }

  private def drawTile(canvas: Canvas, tile: Tile): Unit = {
    fill(canvas, tile.box, tile.box.width / 16, tile.shade)
    val size = Layout.textSize(tile.box.height, tile.rank)
    if(size > 0) write(canvas, tile.box, digits(tile.number), size, tile.textShade)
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
    // The circles stay in the box
    assert(d <= box.width && d <= box.height)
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
