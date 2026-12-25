package game2048

import sgl.html5.testing.{BrowserSuite, Key, Page}

/** Plays the web build in a real browser: with the keys on a desktop, and by swiping on a phone. */
class WebTest extends BrowserSuite {
  private def best(page: Page): Int = page.evaluate("Number(localStorage.getItem('best') || 0)").double.toInt

  // The tiles are still moving for a while after each move
  private def settle(page: Page): Unit = for(_ <- 0 until 8) page.nextFrame()

  test("the keys play the game, and the best score is kept") {
    withSite("web_site") { (page, url) =>
      page.resize(580, 720)
      page.open(url)
      settle(page)
      val keys = Vector(Key.Left, Key.Down, Key.Right, Key.Down)
      for(i <- 0 until 40) {
        page.keyboard.down(keys(i % 4))
        page.keyboard.up(keys(i % 4))
        settle(page)
      }
      save(page, "desktop")
      val reached = best(page)
      assert(reached > 0)
      page.open(url)
      settle(page)
      assert(best(page) == reached)
      assert(page.errors.isEmpty)
    }
  }

  test("swipes play the game on a phone") {
    withSite("web_site") { (page, url) =>
      page.resize(390, 844, 3.0)
      page.open(url)
      page.evaluate("localStorage.clear()")
      page.open(url)
      settle(page)
      val (x, y) = (195.0, 480.0)
      for(i <- 0 until 16) {
        val (dx, dy) = Vector((-120.0, 0.0), (0.0, 120.0), (120.0, 0.0), (0.0, 120.0))(i % 4)
        page.touch.start(x, y)
        page.touch.move(x + dx, y + dy)
        page.touch.end()
        settle(page)
      }
      save(page, "phone")
      assert(best(page) > 0)
      assert(page.errors.isEmpty)
    }
  }
}
