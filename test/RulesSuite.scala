package game2048

import org.scalatest.funsuite.AnyFunSuite

/** Stainless proves the rules: these tests run them, to see that they are the
  * rules of the real game. */
class RulesSuite extends AnyFunSuite {
  // Written as the tiles show, with . for an empty cell.
  private def line(text: String): Line = {
    val r = text.split(" ").map(t => if(t == ".") 0 else Integer.numberOfTrailingZeros(t.toInt))
    Line(r(0), r(1), r(2), r(3))
  }
  private def board(rows: String*): Board = Board(line(rows(0)), line(rows(1)), line(rows(2)), line(rows(3)))

  test("a line slides as in the real game") {
    for((before, after, gained) <- Seq(
      ("2 2 2 .", "4 2 . .", 4), ("4 2 2 .", "4 4 . .", 4), ("2 2 2 2", "4 4 . .", 8), ("2 2 4 8", "4 4 8 .", 4),
      (". . . 2", "2 . . .", 0), ("2 . . 2", "4 . . .", 4), ("2 4 2 4", "2 4 2 4", 0), ("4 4 8 .", "8 8 . .", 8),
      ("1024 1024 . 2", "2048 2 . .", 2048)
    )) {
      val slide = line(before).slid
      assert(slide.line == line(after) && slide.gained == gained, before)
    }
  }

  test("a board slides in the four directions") {
    val start = board("2 . . .", "2 . . 4", ". . . .", ". . . 4")
    assert(start.slid(Up).after == board("4 . . 8", ". . . .", ". . . .", ". . . ."))
    assert(start.slid(Down).after == board(". . . .", ". . . .", ". . . .", "4 . . 8"))
    assert(start.slid(Left).after == board("2 . . .", "2 4 . .", ". . . .", "4 . . ."))
    assert(start.slid(Right).after == board(". . . 2", ". . 2 4", ". . . .", ". . . 4"))
  }

  test("a game ends when no tile can move, and only then") {
    val end = board("2 4 2 4", "4 2 4 2", "2 4 2 4", "4 2 4 2")
    assert(Game(end, 0, 0, false).phase == Over)
    assert(Game(end.updated(Cell(3, 3), 2), 0, 0, false).phase == Playing)
    val won = end.updated(Cell(0, 0), Rank.Goal)
    assert(Game(won, 0, 0, false).phase == Won && Game(won, 0, 0, true).phase == Over)
  }

  test("random games to their end") {
    val random = new java.util.Random(2048)
    def dice() = Dice(random.nextInt(), random.nextInt())
    for(_ <- 1 to 300) {
      var session = Session.start(dice(), dice(), 0)
      var turns = 0
      while(session.game.phase == Playing) {
        val before = session.game
        val direction = Seq(Left, Down, Right, Up)(random.nextInt(4))
        session = session.run(SlideTo(direction), dice(), dice())
        if(session.game != before) {
          turns += 1
          val added = session.game.board.points - before.board.points
          assert(added == 2 || added == 4)
        } else assert(!before.board.canSlide(direction))
      }
      assert(turns > 10 && session.game.score <= session.game.board.worth)
    }
  }
}
