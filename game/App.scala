package game2048

import _root_.sgl._

import stainless.covcollection._
import stainless.lang.StaticChecks._

/** Connects the game to the platform: the input, the frames, and the best score. */
trait AbstractApp extends Application with View {
  this: CanvasProvider & WindowProvider & SystemProvider & SaveComponent =>

  private val random = new java.util.Random
  private def dice(): Dice = Dice(random.nextInt(), random.nextInt())

  private var session = Session.start(Dice(0, 1), Dice(0, 1), 0)
  private var savedBest = 0
  // Where a finger or the mouse went down
  private var press: Option[(Int, Int)] = None

  override def create(): Unit = {
    savedBest = scala.math.max(0, Save.getIntOrElse("best", 0))
    session = Session.start(dice(), dice(), savedBest)
    Input.setInputProcessor(new PointerInputProcessor {
      override def keyDown(key: Input.Keys.Key): Boolean = {
        key match {
          case Input.Keys.Up | Input.Keys.W => run(SlideTo(Up))
          case Input.Keys.Down | Input.Keys.S => run(SlideTo(Down))
          case Input.Keys.Left | Input.Keys.A => run(SlideTo(Left))
          case Input.Keys.Right | Input.Keys.D => run(SlideTo(Right))
          case Input.Keys.N => run(NewGame)
          case Input.Keys.Enter | Input.Keys.Space => run(Next)
          case _ => ()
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
            Gesture.swipe(fromX, fromY, x, y, 3 * layout.unit) match {
              case Some(direction) => run(SlideTo(direction))
              case None => Session.pressed(layout, session.game, x, y) match {
                case Some(command) => run(command)
                case None => ()
              }
            }
          case _ => ()
        }
        press = None
        true
      }
    })
  }

  private def run(command: Command): Unit = {
    session = session.run(command, dice(), dice())
    if(session.game.best > savedBest) {
      savedBest = session.game.best
      Save.putInt("best", savedBest)
    }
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
