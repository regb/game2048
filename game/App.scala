package game2048

import _root_.sgl._

import stainless.covcollection._
import stainless.lang.StaticChecks._

/** Connects the game to the platform: the input, the frames, and the best score. */
trait AbstractApp extends Application with View {
  this: CanvasProvider & WindowProvider & SystemProvider & SaveComponent =>

  private val random = new java.util.Random
  private def dice(): Dice = Dice(random.nextInt(), random.nextInt())

  private var session = Session.Initial
  // The best score that is shown has always been saved
  require(session.game.best == 0 || AbstractSave.wasPutInt("best", session.game.best))
  // Where a finger or the mouse went down
  private var press: Option[(Int, Int)] = None

  override def create(): Unit = {
    val best = scala.math.max(0, Save.getIntOrElse("best", 0))
    session = Session.start(dice(), dice(), best)
    Input.setInputProcessor(new PointerInputProcessor {
      override def keyDown(key: Input.Keys.Key): Boolean = {
        Controls.pressed(key) match {
          case Some(command) => run(command)
          case None => ()
        }
        true
      }
      override def pointerDown(x: Int, y: Int, pointer: Int, button: Input.MouseButtons.MouseButton): Boolean = {
        press = Some((x, y))
        true
      }
      override def pointerUp(x: Int, y: Int, pointer: Int, button: Input.MouseButtons.MouseButton): Boolean = {
        (press, currentLayout) match {
          case (Some((fromX, fromY)), Some(layout)) =>
            Controls.released(layout, session.game, fromX, fromY, x, y) match {
              case Some(command) => run(command)
              case None => ()
            }
          case _ => ()
        }
        press = None
        true
      }
    })
  }

  private def run(command: Command): Unit = {
    val next = session.run(command, dice(), dice())
    val best = next.game.best
    if(best != session.game.best) Save.putInt("best", best)
    session = next
  }

  /** A time between two frames in milliseconds, and no more than an animation takes. */
  private def millis(seconds: Double): Int = {
    require(0.0 <= seconds && seconds <= 1.0e9)
    if(seconds >= 1.0) Motion.TotalMillis
    else {
      val whole = (seconds * 1000.0).toInt
      if(whole > Motion.TotalMillis) Motion.TotalMillis else whole
    }
  }.ensuring(res => 0 <= res && res <= Motion.TotalMillis)

  override def frame(dt: Double): Unit = {
    session = session.after(millis(dt))
    withFrameCanvas(canvas => drawFrame(canvas, session))
  }
}
