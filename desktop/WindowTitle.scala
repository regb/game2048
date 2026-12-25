package game2048

import _root_.sgl._
import _root_.sgl.util.LoggingProvider

/** The title of the window on the desktop. */
trait WindowTitle extends _root_.sgl.awt.AWTWindowProvider {
  this: CanvasProvider & SystemProvider & LoggingProvider =>

  override val frameTitle: String = "2048"
}
