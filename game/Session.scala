package game2048

import stainless.covcollection._
import stainless.lang.StaticChecks._

/** What the player asks for. */
sealed abstract class Command
final case class SlideTo(direction: Direction) extends Command
case object NewGame extends Command
/** The button over the board, at the end of a game. */
case object Next extends Command

/** All the state between two frames: the game, and the animation of its last
  * turn. A new move does not wait for the end of the animation. */
final case class Session(game: Game, turn: Option[Turn], millis: Int) {
  require(0 <= millis && millis <= Motion.TotalMillis)
  require(turn match {
    case Some(last) => last.after.board == game.board && last.after.score == game.score
    case None => true
  })

  def isAtRest: Boolean = turn.isEmpty || millis == Motion.TotalMillis

  /** Some milliseconds went by. */
  def after(elapsed: Int): Session = {
    require(0 <= elapsed && elapsed <= Motion.TotalMillis)
    val total = millis + elapsed
    Session(game, turn, if(total > Motion.TotalMillis) Motion.TotalMillis else total)
  }.ensuring(res => res.game == game && res.millis >= millis)

  def run(command: Command, first: Dice, second: Dice): Session = {
    command match {
      case SlideTo(direction) => game.play(direction, first) match {
        case Some(turn) => Session(turn.after, Some(turn), 0)
        case None => this
      }
      case NewGame => Session.start(first, second, game.best)
      case Next => game.phase match {
        case Won => Session(game.continued, turn, millis)
        case Over => Session.start(first, second, game.best)
        case Playing => this
      }
    }
  }.ensuring(res => res.game.best >= game.best)
}

object Session {
  def start(first: Dice, second: Dice, best: Int): Session = {
    require(best >= 0)
    Session(Game.start(first, second, best), None, 0)
  }.ensuring(_.game.best == best)

  /** What a touch or a click asks for. */
  def pressed(layout: Layout, game: Game, x: Int, y: Int): Option[Command] =
    if(layout.newGame.has(x, y)) Some(NewGame)
    else if(game.phase != Playing && layout.messageButton.has(x, y)) Some(Next)
    else None
}
