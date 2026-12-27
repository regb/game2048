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

It needs [Bazelisk](https://github.com/bazelbuild/bazelisk) (as `bazel`) and a C
compiler, such as the `build-essential` package of Ubuntu.

Arrow keys, WASD or a swipe move the tiles. N starts a new game, and Enter
presses the button at the end of one.

## What is proved

The rules (`game/Rules.scala`):

- A line slides as a player would say it: going from the side the tiles slide
  to, two equal tiles that follow each other become one, which does not merge
  again. No hole is left between tiles.
- The game is over exactly when no direction does anything.
- After a move that does something there is always room for the new tile. It
  goes to an empty cell, and changes no other one. Every empty cell can get it,
  each from a number of its own.
- The sum of the tiles only grows by the new tile. The score grows by the tiles
  that merged, and never overflows. The best score is the highest one.
- In the animation, each tile goes to a tile that shows it, or that it merged
  into, and tiles never pass one another. A move to the left goes to the left of
  the screen, and so on.

The drawing (`game/Layout.scala`, `game/Scene.scala`, `game/View.scala`):

- A frame is a list of things to draw. Each tile of the board is in it with its
  number, and there are as many tiles as on the board, also while they move. At
  rest, there is one in each cell that has a tile, and none in the others.
- The background comes first and then the tiles, and only the end of a game is
  drawn over them. The score and the best score are written in their boxes.
- The whole layout is in the safe area of the window, whatever its size, and no
  larger one fits. There is one as soon as the safe area has 39 by 49 pixels.
  The title, the scores, the button and the board do not overlap.
- Tiles stay on the board while they move, and at rest no two of them touch.
- Every text is inside of its box, by the size that SGL measures. The number of
  a tile differs enough in brightness from the tile, and so do the texts of the
  header and of the buttons. No two kinds of tiles have the same color.
- Everything that SGL requires of the calls to its canvas holds.

The controls (`game/Controls.scala`): each key does what it should and no other
one does it, a swipe goes the way that the finger went most, and a tap does what
the button under it says.

`game/App.scala`, which connects the game to the input and the save, is
verified against the contracts of SGL. The best score on the screen is always
the last one that was given to SGL to save, or read from it.

## What is trusted

That `View` draws the list: it goes through it in a few lines, and what is proved
of them is that each call is valid, not that there is one for each thing.

That a backend respects the contracts of SGL (for the desktop and the browser,
that is proved in SGL's branch `sgl-verified`, against a model of the Java and
browser APIs they call), and that a number is turned into the right text. The
message at the end of a game is over the board, and its readability is not
proved. Also, SGL's contracts do not say which pixels a call changes: it took a
screenshot to see that `drawOval` takes the center of the oval.

## Verifying it

Besides the above, it needs a Stainless from the branch `sgl-verified` of <https://github.com/regb/stainless>,
sbt to build it, z3 and cvc5 on the PATH, and Java 21. All of it is proved with this commit:

```bash
git clone --recurse-submodules -b sgl-verified https://github.com/regb/stainless.git
cd stainless
git checkout 6017505451a72860faf1c8bdb77b42f28624c329 && git submodule update
sbt stainless-dotty/compile "export stainless-dotty/Runtime/dependencyClasspath"
cd ../game2048    # this repository, next to stainless
STAINLESS_HOME=../stainless ./verify.sh
```

`./verify.sh --vacuity` checks that the proofs do not hold for nothing: false
cannot be proved, in a few seconds each, at the end of any lemma or of the methods
that draw or connect the game, as it could if contracts contradicted each other.

The commit of SGL that it is verified against is the one in `MODULE.bazel`.

## Origin

The game started from [`WIP/game2048`](https://github.com/epfl-lara/bolts/tree/ae6b0ec4e0628fc99c08b3b62f790a93a1bd0f64/WIP/game2048)
of epfl-lara/bolts, which is under the Apache License 2.0. There, 57 of 58
conditions are proved, once a method that Stainless rejects (`cells`) is removed.
Its contracts allow `2 2 2 _` to become `2 4 _ _` instead of `4 2 _ _`, and a
tile to merge twice in a move, so the rules here are written anew.
