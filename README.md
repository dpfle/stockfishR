# stockfishR

Drive the [Stockfish](https://stockfishchess.org) chess engine from R.

stockfishR starts a Stockfish process, talks to it over UCI (the Universal
Chess Interface), and gives you search results as data frames. It also
converts between SAN (`"Nxe5+"`) and UCI (`"f3e5"`) move notation, using the
engine itself as the move generator.

The engine is **not** bundled (it's GPL-3 and platform specific). Install it
separately; an `install_stockfish()` helper is planned.

## Installation

```r
# install.packages("remotes")
remotes::install_github("dpfle/stockfishR")
```

Then install Stockfish, e.g. `sudo apt install stockfish` (Debian/Ubuntu),
`brew install stockfish` (macOS), or a binary from
<https://stockfishchess.org/download/>. stockfishR looks for it in this order
(see `?stockfish_path`):

1. `options(stockfishR.path = "...")`
2. the `STOCKFISH_PATH` environment variable (e.g. in `~/.Renviron`)
3. engines installed under `stockfish_engines_dir()`
4. `stockfish` on the `PATH`, `/usr/games`, Homebrew's `bin`

## Quick start

```r
library(stockfishR)

sf <- Stockfish$new(options = list(Threads = 1, Hash = 64, UCI_ShowWDL = TRUE))

# Search the Ruy Lopez to depth 18
res <- sf$analyse(moves = c("e2e4", "e7e5", "g1f3", "b8c6", "f1b5"), depth = 18)
res              # lines of play, best move, scores
res$final        # one row per line (see ?sf_search for the columns)
res$info         # every info line: how the evaluation evolved with depth

# Compare candidate moves
sf$analyse_moves(san = c("a6", "Nf6", "f6"), moves = c("e2e4", "e7e5", "g1f3", "b8c6", "f1b5"), depth = 14)

# Notation
san_to_uci(c("e4", "e5", "Nf3"), engine = sf)
uci_to_san(c("e2e4", "e7e5", "g1f3"), engine = sf)
read_pgn_moves("game.pgn", engine = sf)

sf$quit()
```

Functions that need an engine default to a shared one, `sf_default()`,
started on first use. So `san_to_uci(c("e4", "e5"))` works without creating
an engine yourself. Replace it with `sf_set_default(Stockfish$new(...))`.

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

## Roadmap

1. Core engine class (this release).
2. Generic wrappers so you don't need `$` methods, e.g. `analyse(...)`.
3. Utilities: game review, win probability, accuracy, plots.
4. `install_stockfish()`: download the right binary for your OS and CPU.

## License

MIT for this package. Stockfish itself is GPL-3 and is installed separately.
