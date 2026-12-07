# stockfishR

Drive the [Stockfish](https://stockfishchess.org) chess engine from R.

> **Independent project.** stockfishR is an unofficial, third-party R
> package. It is not affiliated with, endorsed by or supported by the
> Stockfish project or its developers. "Stockfish" refers to their engine,
> which this package talks to but does not include. Please report problems
> with stockfishR to [this repository's issues](https://github.com/dpfle/stockfishR/issues),
> not to the Stockfish team.

stockfishR starts a Stockfish process, talks to it over UCI (the Universal
Chess Interface), and gives you search results as data frames. It also
converts between SAN (`"Nxe5+"`) and UCI (`"f3e5"`) move notation, using the
engine itself as the move generator.

On top of that it reviews games (evaluations and the engine's own
win/draw/loss probabilities),
ranks every legal move at every ply, draws evaluation graphs, plays
engine-vs-engine games and writes PGN.

The engine is **not** bundled (it's GPL-3 and platform specific).
`install_stockfish()` downloads an official build for your OS and CPU.

## Installation

Requires R 4.0.0 or later.

```r
# install.packages("pak")
pak::pak("dpfle/stockfishR")           # development version
pak::pak("dpfle/stockfishR@v0.2.0")    # a fixed release
```

`remotes::install_github("dpfle/stockfishR")` works too.
(`devtools::install_github()` is deprecated in favour of pak.)

On Windows, pak needs [Rtools](https://cran.r-project.org/bin/windows/Rtools/)
to install from GitHub, even though stockfishR is pure R.
`remotes::install_github("dpfle/stockfishR")` installs without Rtools.

Then get the engine:

```r
stockfishR::install_stockfish()       # latest official build for this machine
stockfishR::install_stockfish("16")   # a specific release (16 or later), kept alongside
```

(`library(stockfishR)` reminds you of this if it can't find an engine.)

Or install it yourself, e.g. `sudo apt install stockfish` (Debian/Ubuntu) or
`brew install stockfish` (macOS). stockfishR looks for an engine in this order
(see `?stockfish_path`):

1. `options(stockfishR.path = "...")`
2. the `STOCKFISH_PATH` environment variable (e.g. in `~/.Renviron`)
3. engines installed by `install_stockfish()`, newest first
4. `stockfish` on the `PATH`, `/usr/games`, Homebrew's `bin`

### Other engines

Any Stockfish binary you already have works, including versions older than
`install_stockfish()` can fetch (e.g. Stockfish 11, the last one with only
the classical hand-crafted evaluation) and forks such as
[Fairy-Stockfish](https://github.com/fairy-stockfish/Fairy-Stockfish).
Point the package at it by path:

```r
options(stockfishR.path = "~/engines/stockfish-11/stockfish")   # or STOCKFISH_PATH
analyse_position(moves = "e4", depth = 20)
```

or run it alongside your usual engine with `Stockfish$new(path = ...)` (see
[Advanced](#advanced-managing-engines-directly)). The options differ between
versions (Stockfish 11 has no `UCI_ShowWDL`, for example); `sf_options()`
lists what a binary has. Variant forks
connect and play standard chess, but variant positions (`UCI_Variant` other
than `chess`) aren't supported: stockfishR's FEN, SAN and PGN code is for
standard chess only. Engines that aren't Stockfish-based (e.g. Leela) don't
work, since stockfishR relies on Stockfish's own commands (`d`, `perft`).

## Quick start

Every function uses a shared engine that starts on first use, so there is
nothing to set up beyond installing the engine once:

```r
library(stockfishR)
install_stockfish()                                     # once per machine

ruy <- c("e4", "e5", "Nf3", "Nc6", "Bb5")               # moves in SAN
# ruy <- c("e2e4", "e7e5", "g1f3", "b8c6", "f1b5")      # UCI works too
print_board(moves = ruy)                                # text diagram

analyse_position(moves = ruy, depth = 18)               # lines, best move, scores
analyse_position("1n2B3/1KP2PPN/3k2nr/R7/8/8/8/8 w - - 0 1")   # any FEN; 1 s search by default

pgn    <- sf_example("opera-game")                      # path to a PGN file
review <- analyse_game(pgn, depth = 14)                 # whole game: one row per move
summary(review)                                         # per side
wdl(review)                                             # engine's win/draw/loss per move
```

A position is given as a FEN (`fen =`), as moves played from the start
(`moves =`), or both (the moves are played from the FEN). Moves are a
character vector, in SAN or UCI. The game-level functions,
`analyse_game()` and `rank_moves()`, also take a PGN file path or PGN text
directly. To search a position from a PGN, read its moves first:

```r
game <- read_pgn_moves(pgn)                             # SAN and UCI moves, tags
analyse_position(moves = head(game$san, 20), depth = 18)   # the position after move 10
```

`analyse()` and `analyse_fen()` are other names for `analyse_position()`,
and `analyse_pgn()` for `analyse_game()`. With no `depth`,
`nodes` or `movetime`, a search runs for one second and says so.

## Vignettes

A set of short vignettes, one per topic, shows every part of the package
with examples and output: searching positions, game review and its plot,
backward vs forward analysis, the engine's win/draw/loss probabilities,
engine settings, the `Stockfish` class, self-play and more. Start with
*Getting started with stockfishR*. They are on the package website,
<https://dpfle.github.io/stockfishR/articles/>, together with the help
pages. They are also in the [`vignettes/`](vignettes) folder, or install
them with the package:

```r
remotes::install_github("dpfle/stockfishR", build_vignettes = TRUE)
browseVignettes("stockfishR")
```

A few well-known games come with the package for trying things out;
`sf_example()` lists them and returns their paths.

## More search functions

A *search function* runs an engine search on one position and reports what
the engine found: `analyse_position()` returns the whole search, and the
others return one part of it or ask a narrower question. They all take
the position the same way (`fen`, `moves`), the same search limits and
engine options, and `engine =`.

```r
best_move(moves = ruy, depth = 18)                      # e.g. "a6" (notation = "uci" for "a7a6")
position_eval(moves = ruy, depth = 18)                  # one-row data frame: the evaluation
compare_moves(c("a6", "Nf6"), moves = ruy, depth = 14)  # compare candidates
threats(moves = ruy, depth = 18)                        # what White threatens

# The same position as a FEN
ruy_fen <- "r1bqkbnr/pppp1ppp/2n5/1B2p3/4P3/5N2/PPPP1PPP/RNBQK2R b KQkq - 3 3"
best_move(fen = ruy_fen, depth = 18)                    # same search as moves = ruy
position_eval(fen = ruy_fen, depth = 18)
```

Position queries take the position the same way but don't search: they
use the engine's move generator.

```r
legal_moves(moves = ruy, notation = "san")
in_check(moves = ruy)
side_to_move(moves = ruy)
fen_after(ruy)                                          # the FEN above

# Notation
san_to_uci(ruy)                                         # "e2e4" "e7e5" ...
uci_to_san(c("e2e4", "e7e5", "g1f3"))                   # "e4" "e5" "Nf3"
read_pgn_moves(pgn)
```

### Search limits and engine options

Engine options go in the same call as the search limits, flat and by name,
and like them apply to that call only. The common ones (`multipv`,
`threads`, `hash`) are named arguments; any other goes in `...`. Every
setting is named in snake_case, for one style across the R interface: an
engine option is its UCI name in snake_case (`UCI_LimitStrength` becomes
`uci_limitstrength`), converted back to the engine's spelling internally.
See "Engine strength" in `?sf_options` for the options that weaken it.

```r
analyse_position(moves = ruy, depth = 18, multipv = 3)       # top three lines
analyse_game(pgn, depth = 14, threads = 4, hash = 256)
analyse_position(moves = ruy, depth = 18, skill_level = 5)   # any other option
```

`sf_options()` lists every argument (our search limits and the binary's
own options) with its default, and changes the shared engine's defaults,
like base R's `options()`. The rule is the one `print(x, digits = 3)`
follows: **an argument to a call applies to that call only; defaults
change only through a setter.**

```r
sf_options()                                            # names, defaults, ranges
old <- sf_options(hash = 512, multipv = 5, movetime = 10000)
analyse_position(moves = ruy)                           # uses those
analyse_position(moves = ruy, multipv = 1)              # one-off override
analyse_position(moves = ruy)                           # five lines again
sf_options(old)                                         # undo
```

### Progress bars

In an interactive session, a search that runs for more than a couple of
seconds shows a progress bar, so a deep search doesn't look hung. It fills
in the units of the limit you gave (depth like Lichess shows it, nodes, or
time), next to the live evaluation and best move:

```
⠙ depth 24/30 ■■■■■■■■■■■■■■■■■■■■■■■■■         80% | +0.31 Nf3 | 14s
```

`analyse_game()` shows one bar over the whole game instead. Turn them off
with `options(stockfishR.progress = FALSE)`; see `?stockfishR-progress`.

## Reviewing games

```r
pgn <- sf_example("opera-game")

review <- analyse_game(pgn, depth = 18)   # one row per move: eval, best move, win/draw/loss
review                                    # scoresheet with evaluations
summary(review)                           # engine moves and mean centipawn loss per side
wdl(review)                               # the engine's win/draw/loss after each move
plot(review)                              # evaluation bar chart, pawns capped at ±10 (ggplot2)

ranked <- rank_moves(pgn, depth = 10)     # every legal move at every ply, ranked
```

## Engine vs engine

```r
weak   <- sf_player(elo = 1500, limits = list(depth = 12))
strong <- sf_player(limits = list(nodes = 2e5))
set.seed(1)
games <- lapply(1:10, function(i) self_play(weak, strong, random_plies = 4))
table(vapply(games, `[[`, "", "result"))
write_pgn(games, "selfplay.pgn")

play_engine(you = "white", elo = 1400)   # or play it yourself in the console
```

## Advanced: managing engines directly

The functions above all drive one shared engine, `sf_default()`. To run
several engines (different versions or settings, parallel work), create
them with the `Stockfish` R6 class. Each object is a running engine process
with its own position and its own defaults, given by name exactly as in the
functions; the methods mirror the functions:

```r
sf <- Stockfish$new(threads = 1, hash = 64, depth = 18)
sf$position(moves = ruy)
sf                                       # engine, defaults, FEN and board

search <- sf$analyse(moves = ruy, multipv = 3)   # depth 18; multipv is one-off
search$final                                     # one row per line (see ?sf_search)
search$info                                      # how the evaluation evolved with depth
wdl(search)                                      # the engine's win/draw/loss per line
old <- sf$set_defaults(multipv = 2, depth = 12)   # a lasting change
sf$defaults
sf$set_defaults(old)                     # undo

analyse_game(pgn, depth = 14, engine = sf)   # any function, with engine =
sf_set_default(sf)                           # or make it the shared engine
sf$quit()
```

## Design notes

* **R6, not S7.** An engine is a long-lived external process with one current
  position: mutable state with a lifecycle. R6's reference semantics match
  that (`sf2 <- sf` is the same engine, methods change it in place), and R6
  finalizers stop the process when the object is garbage collected. S7
  objects are values that are copied on modification, which doesn't fit a
  process handle. S7 may still suit the *results* (e.g. typed search or game
  objects) later; for now those are plain S3 lists.
* **Not a singleton.** You can run several engines at once (different
  settings, parallel work). `sf_default()` is a convenience, not a
  restriction.
* **Synchronous.** Every state-changing call waits for the engine to
  acknowledge it, so errors surface where they're caused. `$go()` blocks;
  Esc/Ctrl-C stops the search cleanly.
* **Classed errors.** Every error has class `stockfishR_error` plus a specific
  class such as `stockfishR_illegal_move` (see `?stockfishR`), so you can
  `tryCatch()` exactly what you mean.

## Development

`./test_fish.sh` documents, installs and tests the package in one go; run
`./test_fish.sh help` for the other commands (`test [filter]`, `document`,
`install`, `check`, `download`).
`./build_site.sh` builds the pkgdown website into `docs/` and opens it, to
preview it before publishing; `./build_site.sh help` lists partial builds.

## License

MIT for this package. Stockfish itself is GPL-3 and is installed separately;
`install_stockfish()` downloads unmodified official builds and keeps the
engine's licence file next to the binary.

stockfishR is an independent project and is not affiliated with or endorsed
by the Stockfish project.
