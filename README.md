# Hospital Food Run

A small 2D pixel-art game written in Haskell with [Gloss](https://hackage.haskell.org/package/gloss).

![A hospital seen from above: the player, a friend in bed, and food in the rooms](docs/screenshot.png)

The idea came from a real experience: I once sneaked food into a hospital for a friend who was looking after another friend.

All code written by me, without AI.

## How to play

Your friend is in a hospital bed, and their health and happiness go down over time. Find food around the hospital and take it to the area around the bed.

| Key | Action |
| --- | --- |
| `W` `A` `S` `D` | Walk |
| `F` | Discard the item you are carrying |

- Walk over an item to pick it up. You can carry one at a time.
- Yogurts raise both health and happiness.
- Burgers, pizza and milkshakes raise happiness but lower health.
- New food appears every 5 seconds while there is free space.

## How to run

You need [GHC 9.4.8 and cabal](https://www.haskell.org/ghcup/), plus OpenGL and GLUT. On Ubuntu, GLUT is in the `freeglut3-dev` package.

```bash
git clone https://github.com/Ostrowskii/haskell-game.git
cd haskell-game
cabal update
cabal run -w ghc-9.4.8 haskell-game
```

Run it from the project folder, because the images are loaded from `src/img`.

## Code structure

| Path | What it does |
| --- | --- |
| `app/Main.hs` | Loads the images and starts the game |
| `src/World.hs` | Game loop, drawing and initial state |
| `src/Types.hs` | Game state and data types |
| `src/Player/` | Movement, wall collision, drawing and inventory |
| `src/Map/` | Hospital map, blocks and food spawning |
| `src/Interface/` | Timer and friend status |
