package game2048

import stainless.annotation.opaque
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
  @opaque
  def after(elapsed: Int): Session = {
    require(0 <= elapsed && elapsed <= Motion.TotalMillis)
    val total = millis + elapsed
    Session(game, turn, if(total > Motion.TotalMillis) Motion.TotalMillis else total)
  }.ensuring(res => res.game == game && res.game.best == game.best && res.millis >= millis)

  @opaque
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
  }.ensuring(res =>
    // The best score is that of this game, or of an earlier one
    res.game.best == (if(res.game.score > game.best) res.game.score else game.best) &&
    (command match {
      case SlideTo(direction) => game.play(direction, first) match {
        case Some(turn) => res.game == turn.after && res.turn == Some[Turn](turn) && res.millis == 0
        case None => res == this
      }
      case NewGame => res.game.score == 0
      case Next =>
        if(game.phase == Won) res.game.board == game.board && res.game.score == game.score && res.game.phase != Won
        else if(game.phase == Over) res.game.score == 0
        else res == this
    })
  )
}

object Session {
  /** Until the best score is read. */
  final val Initial = start(Dice(0, 1), Dice(0, 1), 0)

  @opaque
  def start(first: Dice, second: Dice, best: Int): Session = {
    require(best >= 0)
    Session(Game.start(first, second, best), None, 0)
  }.ensuring(res => res.game.best == best && res.game.score == 0 && res.isAtRest)
}
