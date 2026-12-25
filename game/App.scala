package game2048

import _root_.sgl._

import stainless.covcollection._
import stainless.lang.StaticChecks._

/** Connects the game to the platform: the input, the frames, and the best score. */
trait AbstractApp extends Application with View {
  this: CanvasProvider & WindowProvider & SystemProvider & SaveComponent =>

  private val random = new java.util.Random
  private def dice(): Dice = Dice(random.nextInt(), random.nextInt())

  /** What `Save` has: whoever changes one changes the other. */
  private var savedBest = 0
  private var session = Session.Initial
  // The best score that is shown is always the saved one
  require(savedBest == session.game.best)
  // Where a finger or the mouse went down
  private var press: Option[(Int, Int)] = None

  override def create(): Unit = {
    val best = scala.math.max(0, Save.getIntOrElse("best", 0))
    val start = Session.start(dice(), dice(), best)
    savedBest = best
    session = start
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
    val isNew = best != savedBest
    session = next
    savedBest = best
    if(isNew) Save.putInt("best", best)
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
