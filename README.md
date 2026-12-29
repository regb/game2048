# 1024 + 1024 = 2048

**[Play verified 2048 online](https://regb.github.io/game2048/)**

[![A game in progress, with a tile of 128](docs/screenshot.png)](https://regb.github.io/game2048/)

The game 2048 for the desktop and the browser, written in Scala with
[SGL](https://github.com/regb/scala-game-library). Its rules, and much of its
drawing, are proved with [Stainless](https://github.com/epfl-lara/stainless):
the code that is verified is the code that runs.

```bash
bazel run //:desktop      # a window
bazel run //:web          # then open http://localhost:8080
bazel test //:game_test   # plays the rules, and random games to their end
bazel test //:web_test    # plays the web build in Chrome, with the keys and by swiping
```

You need [Bazelisk](https://github.com/bazelbuild/bazelisk) (as `bazel`) and a C
compiler (`build-essential` on Ubuntu).

Play with the arrow keys, WASD or swipes. N starts a new game, and Enter presses
the button at the end of one.

## What is proved

**Rules** (`game/Rules.scala`)

- Tiles slide and merge as in the real game, each at most once in a move.
- A new tile goes to an empty cell, and every empty cell can get it.
- The game is over exactly when no move is possible.
- The score grows by the tiles that merged, and never overflows.

**Controls** (`game/Controls.scala`): each key, swipe and tap does what it should,
and a move to the left goes to the left of the screen.

**Drawing** (`game/Layout.scala`, `game/Scene.scala`, `game/View.scala`)

- A frame is a list of things to draw. It has every tile of the board with its
  number, and no others, and only the end of a game is over them.
- The layout is the largest that fits in the window, and its parts do not overlap.
- Tiles stay on the board while they move, and no two of them touch at rest.
- A text that is drawn is inside of its box, and its color can be told from the one
  behind it, but for the message at the end of a game.

**The rest** (`game/App.scala`): the best score on the screen, unless it is 0, has been
given to `Save` under the name `best`. This class is only verified against the contracts of SGL and
of the game: not that it terminates, or throws no exception.

All calls to SGL respect its contracts.

## What is not proved

- That `View` draws all of the list: it goes through it in a few lines.
- That a text is drawn: one that does not fit in any size is left out.
- That a number is turned into the right text (`digits` in `game/View.scala`).
- Which pixels a call to SGL changes.
- That SGL respects its own contracts. For the desktop and the browser, that is
  proved in its branch below.

SGL and Stainless are not the main versions, but branches made for this:

- [`sgl-verified` of SGL](https://github.com/regb/scala-game-library/tree/sgl-verified)
  has the contracts. The game is also built with it.
- [`sgl-verified` of a fork of Stainless](https://github.com/regb/stainless/tree/sgl-verified)
  reads the contracts of libraries, and verifies classes such as `App` against
  contracts only. The proofs rely on these changes too.

## Bugs that Stainless catches

Each commit below adds one bug to the game, in a `bug/` branch of its own. Its
message has what Stainless says of it. The unit tests miss 8 of the 12.

| Bug | Found by the unit tests | Counterexample of Stainless |
|---|---|---|
| [The game is over although two tiles can still merge](https://github.com/regb/game2048/commit/43a52b5920e77a71f1e08a845b72d40ff8677d5c) | no | a board |
| [The length of a swipe overflows](https://github.com/regb/game2048/commit/4ac2f443e41d2bb5ca0472847183a8a94e8074ea) | no | a swipe |
| [A tile that merged is one pixel too large](https://github.com/regb/game2048/commit/c81f3c05be0d6e7dbc1496b9c56c8c3c681460bc) | no | a layout |
| [The number on the tile of 128 is too pale](https://github.com/regb/game2048/commit/6a21a10965b199a64bc8e569de130405ed3e54e0) | no | the tile |
| [The corners of a wide box are too round](https://github.com/regb/game2048/commit/d44c451f1383a5ff8bb7cc3b7c250179259ecf1a) | no | a box |
| [A long frame goes past the end of the animation](https://github.com/regb/game2048/commit/64f2cb8730b67420b4031f012ba3b2ab618b7166) | no | a time |
| [The best score is one move late](https://github.com/regb/game2048/commit/92064943bf7fe8c1355f88f6c7f5ba18f85ab33a) | no | not proved |
| [The best score is only saved when the game is over](https://github.com/regb/game2048/commit/e8d2187aa956ff784a2477523a07d1e383a445b2) | no | not proved |
| [The absolute value of the smallest `Int` is negative](https://github.com/regb/game2048/commit/6149c71f4dc740c5c48bd001c8d7bd97db898b98) | yes | the number |
| [The last empty cell never gets a new tile](https://github.com/regb/game2048/commit/cd7bf96807cf6d345bab2242dc6604b3b7c82ce8) | yes | a board and a cell |
| [A tile merges twice in a move](https://github.com/regb/game2048/commit/f4380e25889a38220b861a9f1300eeee5eb23575) | yes | not proved |
| [Up and down are swapped, everywhere](https://github.com/regb/game2048/commit/03bc89e791a1513274010f0ef52e6911d674aa02) | yes | not proved |

"Not proved" is a timeout, on a condition that is proved without the bug.

## Verifying it

You also need sbt, Java 21, and z3 and cvc5 on the PATH. Build the branch of
Stainless next to this repository:

```bash
git clone --recurse-submodules -b sgl-verified https://github.com/regb/stainless.git
cd stainless
git checkout d19ef9216168cd748fa03378b71f91f35fed9a51 && git submodule update
sbt stainless-dotty/compile "export stainless-dotty/Runtime/dependencyClasspath"
cd ../game2048
STAINLESS_HOME=../stainless ./verify.sh             # a few minutes
STAINLESS_HOME=../stainless ./verify.sh --vacuity   # looks for contracts that contradict each other
```

## Origin

The game started from [`WIP/game2048`](https://github.com/epfl-lara/bolts/tree/ae6b0ec4e0628fc99c08b3b62f790a93a1bd0f64/WIP/game2048)
of epfl-lara/bolts (Apache License 2.0). Its contracts allow a tile to merge twice
in a move, so the rules here are written anew.
