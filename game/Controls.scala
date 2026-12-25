package game2048

import _root_.sgl.Input

import stainless.covcollection._
import stainless.lang.ghost
import stainless.lang.StaticChecks._

/** What the player asks for with the keys, a finger or the mouse. That `Left`
  * is the left of the screen is `Layout.slidesOnScreen`. */
object Controls {
  /** The arrows and WASD slide the tiles. */
  def pressed(key: Input.Keys.Key): Option[Command] = {
    key match {
      case Input.Keys.Up | Input.Keys.W => Some(SlideTo(Up))
      case Input.Keys.Down | Input.Keys.S => Some(SlideTo(Down))
      case Input.Keys.Left | Input.Keys.A => Some(SlideTo(Left))
      case Input.Keys.Right | Input.Keys.D => Some(SlideTo(Right))
      case Input.Keys.N => Some(NewGame)
      case Input.Keys.Enter | Input.Keys.Space => Some(Next)
      case _ => None
    }
  }.ensuring(res =>
    (res == Some[Command](SlideTo(Left))) == (key == Input.Keys.Left || key == Input.Keys.A) &&
    (res == Some[Command](SlideTo(Right))) == (key == Input.Keys.Right || key == Input.Keys.D) &&
    (res == Some[Command](SlideTo(Up))) == (key == Input.Keys.Up || key == Input.Keys.W) &&
    (res == Some[Command](SlideTo(Down))) == (key == Input.Keys.Down || key == Input.Keys.S) &&
    (res == Some[Command](NewGame)) == (key == Input.Keys.N) &&
    (res == Some[Command](Next)) == (key == Input.Keys.Enter || key == Input.Keys.Space)
  )

  /** A finger, or the mouse, went down at one place and up at another one: a
    * swipe wherever it is, and otherwise a button where it went up. */
  def released(layout: Layout, game: Game, fromX: Int, fromY: Int, toX: Int, toY: Int): Option[Command] = {
    // The two buttons are apart, so the order does not matter
    ghost(Area.nothingOverlaps())
    ghost(Layout.apartInPixels(layout, Area.NewGame, Area.Board))
    ghost(Layout.containsInPixels(layout, Area.Board, Area.MessageButton))
    Gesture.swipe(fromX, fromY, toX, toY, 3 * layout.unit) match {
      case Some(direction) => Some(SlideTo(direction))
      case None =>
        if(layout.newGame.has(toX, toY)) Some(NewGame)
        else if(game.phase != Playing && layout.messageButton.has(toX, toY)) Some(Next)
        else None
    }
  }.ensuring(res =>
    (Gesture.swipe(fromX, fromY, toX, toY, 3 * layout.unit) match {
      case Some(direction) => res == Some[Command](SlideTo(direction))
      case None =>
        val onNext = game.phase != Playing && layout.messageButton.has(toX, toY)
        (res == Some[Command](NewGame)) == layout.newGame.has(toX, toY) && (res == Some[Command](Next)) == onNext &&
        res.isEmpty == (!layout.newGame.has(toX, toY) && !onNext)
    })
  )
}
