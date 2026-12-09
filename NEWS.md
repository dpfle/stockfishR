# stockfishR (development version)

# stockfishR 0.3.0

This release adds ways to see and choose the engine the package uses by
default, and a vignette on loading your own games. There are no breaking
changes.

## New features

* `stockfish_installed()` has a new `active` column marking the engine the
  package uses by default: the one `sf_default()` is running, or else the
  one `stockfish_path()` would pick.
* `sf_set_default(version = "17")` makes an installed version the default
  engine. For a version that isn't installed, the error lists the installed
  versions.

## Bug fixes

* A search could fail with "Cannot find progress bar" when its progress bar
  reached 100% before the engine's `bestmove` (e.g. a `movetime` search
  running slightly past its time).

## Documentation

* New vignette "Loading games and positions": your own games as PGN files,
  PGN text, `read_pgn_moves()` results or move vectors, files with several
  games, and positions as FEN.
* The "Getting started" vignette and the reference index describe the
  naming rule: `stockfish_*` functions are about the engine program on
  disk, `sf_*` functions about a running engine.
* README: on Windows, pak needs Rtools to install from GitHub;
  `remotes::install_github()` installs without it.

## Other

* `DESCRIPTION` now declares `NeedsCompilation: no`.

# stockfishR 0.2.0

This release reorganises how engine settings are given, reports the
engine's own win/draw/loss probabilities, and removes the scoring models
that were layered on top of the engine (Win%, accuracy, move classes).
Several functions are renamed. Renamed and removed functions have no
aliases, so code written for 0.1.0 may need changes; the breaking changes
are listed first.

## Breaking changes

### Renamed functions and arguments

* `evaluate()` is now `position_eval()`, a getter named for what it returns
  (pairs with `best_move()`).
* `analyse_moves()` is now `compare_moves()`, and `$analyse_moves()` is
  `$compare_moves()`. It takes the candidate moves as one `candidates`
  argument, in SAN or UCI (mixed is fine), instead of separate `san` and
  `uci` arguments; `fen` and `moves` still give the position, as in
  `analyse_position()`.
* `analyse_move_scores()` is now `rank_moves()`.

### Engine settings

Search limits and engine options are now given the same way everywhere:
flat, by name, in snake_case (`multipv`, `skill_level`, `uci_showwdl`),
converted to the engine's own option names internally. An argument to a
call applies to that call only; defaults change only through a setter, as
with `print(x, digits = 3)` versus `options(digits = 3)`.

* `Stockfish$new()` takes settings as arguments, like the search functions:
  `Stockfish$new(threads = 4, hash = 256, depth = 18, skill_level = 10)`, or
  one unnamed list of them. The `options = list()` argument is removed.
* `timeout` now only means the search timeout, and is a default like any
  other setting: `Stockfish$new(depth = 30, timeout = 600)`. The wait for an
  engine to start, in `$new()` and `$restart()`, comes from the new R option
  `stockfishR.startup_timeout` (30 seconds).
* `sf_options()` now lists and sets the shared engine's defaults
  (`sf_options(...)` is `sf_default()$set_defaults(...)`) instead of keeping
  session settings that applied to whichever engine was used. An engine you
  create keeps its own defaults. The `session` column of its listing is now
  `value`.
* The R option `stockfishR.default_options` is now `stockfishR.defaults` and
  takes the same snake_case settings, limits included, e.g.
  `options(stockfishR.defaults = list(threads = 1, depth = 18))`.

### Results

* Search results have `win`, `draw` and `loss` (0 to 1, from the side to
  move's view) in place of the per-mille `wdl_w`, `wdl_d` and `wdl_l`. The
  engine starts with `UCI_ShowWDL` on (`uci_showwdl = FALSE` turns it off).
* `analyse_game()`: `cp_loss` is now the plain difference of the evaluations
  before and after the move, from the mover's view. It is no longer clipped
  to ±1000, floored at 0, or set to 0 for the engine's own move, and it is
  `NA` when either evaluation is a mate. `summary()` gives `moves`,
  `engine_moves` (moves that were the engine's choice) and `mean_cp_loss`
  per side.
* `analyse_game()` searches the positions backward (last to first) by
  default, keeping the hash table between positions, so earlier positions
  benefit from what was found later. `direction = "forward"` searches in
  game order. Results are in game order either way. Backward suits
  reviewing a single game; forward gives every position the same search,
  which suits comparisons across games.
* `best_move()` returns SAN by default (`notation = "uci"` for UCI). It still
  returns a plain string, so it works in `sapply()`.
* Printing a `Stockfish` object no longer shows the path to the engine
  binary, so printed output can be shared as is. The path is in `$path`
  (`sf_default()$path` for the shared engine).

### Installing

* `uninstall_stockfish()` with no version deletes nothing and lists the
  installed versions.
* `install_stockfish()` checks `version` and refuses versions before 16:
  official builds are on GitHub from Stockfish 16 on.

## Removed

Game review now reports engine output only. The following are definitions
layered on the engine rather than engine output, and are removed with no
aliases:

* `win_pct()` (Lichess's Win% curve), `move_accuracy()`, `game_accuracy()`
  and `classify_move()` (Chess.com's move-class thresholds).
* The `wp_before`, `wp_after`, `wp_loss`, `accuracy` and `class` columns of
  `analyse_game()`. `move_table()` and printing drop the classes and the
  accuracy line.
* `plot_review()` (the Win% graph with marked mistakes). `plot()` on a
  review now draws evaluation bars (see below).
* The move-ranking plot: `plot_move_heatmap()`, `plot_filename()` and
  `plot()` on a `rank_moves()` result. `rank_moves()` itself stays.

The removed code is in `R/review.R` and
`tests/testthat/test-review-scoring.R` at tag `v0.1.0`, and in its last form
at commit 809931f.

## New features

### Engine settings

* The search functions (`analyse_position()`, `best_move()`,
  `position_eval()`, `compare_moves()`, `analyse_game()`, `rank_moves()`,
  `play_engine()`, `threats()`) take engine settings for a single call. The
  common ones are named arguments (`depth`, `nodes`, `movetime`, `multipv`,
  `threads`, `hash`; default `NULL`, meaning not given); any other search
  limit or UCI option goes in `...`, e.g. `skill_level = 5`. Option names
  are matched ignoring case, spaces and underscores, and the engine's
  previous values are restored when the call returns. `$analyse()` and
  `$compare_moves()` accept the same one-off settings.
* Every engine carries its own defaults, for search limits as well as
  options: given to `Stockfish$new()`, changed with the new
  `$set_defaults()` (which returns the old values invisibly, for undo), and
  shown by the new `$defaults` field and by `print()`. Precedence is call,
  then engine default, then the function's fallback limit.
* `sf_options()` lists every setting the search functions accept (search
  limits and the engine's UCI options) with its value, and sets the shared
  engine's defaults, like base R's `options()`: `old <- sf_options(hash =
  512, multipv = 5)`, then `sf_options(old)` to undo.
* `analyse_position()`, `compare_moves()`, `best_move()` and
  `position_eval()` no longer need a search limit: with none given they
  search for `movetime = 1000` (one second). `analyse_game()` falls back to
  `depth = 18` and `play_engine()` to `nodes = 100000`. The first time each
  fallback is used in a session, a message says which limit was used and
  how to choose one.
* An engine with an option named like one of the functions' arguments
  (`fen`, `engine`, a search limit, ...) warns at startup, since that option
  can only be set with `$set_option()`. Stockfish has none.
* `?stockfishR` lists all of the package's R options.

### Win/draw/loss

* Searches report Stockfish's own win/draw/loss probabilities (see Breaking
  changes). `position_eval()` adds `win`, `draw` and `loss` columns, and
  `analyse_game()` adds `white_win`, `draw` and `black_win`. stockfishR
  reports the engine's model and does not compute its own.
* New `wdl()` extracts those probabilities from a stored result, as `coef()`
  does from a model: one row per line for `analyse_position()`, one row per
  move for `analyse_game()`, from White's view (`pov = "white"`, the
  default) or the mover's (`pov = "mover"`).

### Positions and moves

* `moves` arguments accept SAN as well as UCI: `analyse_position(moves =
  c("e4", "e5", "Nf3"))`, `sf$position(moves = ...)`, and so every function
  built on it. UCI-shaped moves are used as they are; the rest are read as
  SAN.
* New `print_board()` draws a position as a text diagram in the console,
  from a FEN (no engine needed) or after a list of moves (showing the last
  move and whether the side to move is in check). `flip = TRUE` shows
  Black's side; `as.matrix()` gives the board as an 8 x 8 matrix. Pieces are
  drawn as FEN letters.
* Printing a `Stockfish` object also draws its current position.
* New `threats()` shows what the opponent threatens: it lets the side to
  move pass (a null move) and searches the position from the opponent's
  side. It takes the same arguments as `analyse_position()`, e.g.
  `multipv = 3` for the top three threats.
* `analyse_position()` is the main name for searching a position;
  `analyse()` stays as a shorter name for the same function. New aliases
  `analyse_fen()` (for `analyse_position()`) and `analyse_pgn()` (for
  `analyse_game()`).

### Game review

* `plot()` on an `analyse_game()` review draws the engine's evaluation after
  every ply as a bar chart (white bars when White is better, black when
  Black is), in pawns from White's view, clipped to `cap = 10` with mates at
  the cap. It returns the ggplot.

### Progress bars

* Long searches show a progress bar in interactive sessions, filled in the
  units of the limit (depth, nodes or time) with the live evaluation and
  best move; `analyse_game()` and `rank_moves()` show one bar per game.
  Turn bars off with `progress = FALSE` or
  `options(stockfishR.progress = FALSE)` (see `?stockfishR-progress`).

### Example games

* New `sf_example()` lists the example games that come with the package and
  returns their paths. Two games are added: Nakamura vs Carlsen (Speed
  Chess Championship final 2016) and Carlsen vs Nakamura (Magnus Carlsen
  Invitational 2021).

### Installing

* `install_stockfish(NULL)` installs the latest release. Tested installing
  16, 17 and the latest (19) side by side. Older engines and forks (tested:
  Stockfish 11, Fairy-Stockfish) work when given by path; see "Other
  engines" in `?stockfish_path` and the README.
* `library(stockfishR)` prints a startup message when no engine can be
  found, pointing to `install_stockfish()`.

## Bug fixes

* Stockfish 17 and later exit on an illegal move. `$position()` now catches
  this, restarts the engine (options re-applied, starting position) and
  raises `stockfishR_illegal_move` with the move and its index, as with
  Stockfish 16 and earlier.
* An invalid search limit (`depth = 0`, `depth = NA`, `depth = 0.5`,
  `nodes = -1`, `depth = c(5, 6)`, ...) reached the engine as no limit, so
  the search ran until the timeout. `$go()` now checks every limit before
  searching: `depth`, `nodes`, `movetime` and `mate` must be positive whole
  numbers and `timeout` a positive number. `$set_defaults()` and
  `sf_player(limits = )` use the same check, and `sf_player()` also rejects
  names that are not search limits when the player is created.
* `as_pgn()` dropped a `FEN` given in `tags` (as in
  `read_pgn_moves()$headers`) and numbered the moves from the standard
  start. That FEN is now the starting position when `fen` is not given;
  `fen` still takes precedence.
* `analyse_game()` given PGN text and `fen` read the moves from the
  standard start instead of `fen`.
* `read_pgn_moves()`: a `;` inside a `{...}` comment no longer cuts off the
  rest of the line. `%` escape lines, a UTF-8 byte order mark and escaped
  quotes in tag values (`\"`) are handled.
* `write_pgn()` accepts a character vector of PGN text, one game per
  string. With `append = TRUE`, a blank line separates the new games from
  those already in the file.
* `score_to_cp()` now gives `-mate_cp` for `mate 0` (the side to move is
  mated) instead of 0.
* `play_engine()` in a non-interactive session looped forever, since
  `readline()` returns `""` at once. It now errors unless an `input`
  function is given.
* `uninstall_stockfish("17")` no longer stops a shared engine running
  Stockfish 17.1.
* `Stockfish$new(path = )` given a folder raises the usual
  `stockfishR_no_engine` error.

## Documentation

* 22 short vignettes, one per topic, covering every function and argument
  with examples, output and figures. They are precomputed (sources in
  `vignettes/*.Rmd.orig`, knitted by `dev/precompute-vignettes.R` or
  `./test_fish.sh vignettes`), so building the package needs no engine.
* Package website at <https://dpfle.github.io/stockfishR>, built with
  pkgdown, with the help pages under Reference and the vignettes under
  Articles. It is published by the manual-only `pkgdown` workflow (Actions
  tab > pkgdown > Run workflow); `./build_site.sh` builds a local preview.
* Every exported function has an example on its help page. Examples that
  need an engine use `@examplesIf`, so they run, and the help pages show
  their output, only when an engine is found.
* Help pages for the search functions document their fallback limit,
  generated from the same internal list the code uses.
* The README installs with `pak::pak("dpfle/stockfishR")`
  (`devtools::install_github()` is deprecated), leads with the functions,
  and moves the `Stockfish` R6 class to an Advanced section. Its section
  on searching shows positions given by `fen =` and games given as PGN.
  Examples throughout lead with SAN.

## Dependencies

* cli is now imported (progress bars).
* knitr and rmarkdown are suggested (vignettes). ggtext, grid and scales are
  no longer suggested.

# stockfishR 0.1.0

First tagged release.

* `Stockfish`, an R6 class that runs one engine process over UCI: options,
  positions, searches parsed into data frames, `$restart()` after a crash.
* `sf_default()` / `sf_set_default()`: a shared engine used by the function
  versions of the methods (`analyse()`, `best_move()`, `evaluate()`,
  `analyse_moves()`, `legal_moves()`, `in_check()`, `fen_after()`,
  `side_to_move()`).
* Move notation: `san_to_uci()`, `uci_to_san()`, `read_pgn_moves()`.
* Game review: `analyse_game()`, `summary()`, `game_accuracy()`,
  `move_table()`, `plot_review()`, and the vectorised `win_pct()`,
  `move_accuracy()`, `classify_move()`, `score_to_cp()`.
* Every legal move scored at every ply: `analyse_move_scores()`,
  `plot_move_heatmap()`, `plot_filename()`.
* Playing: `sf_player()`, `self_play()`, `play_engine()`, `as_pgn()`,
  `write_pgn()`.
* `install_stockfish()`, `stockfish_installed()`, `uninstall_stockfish()`:
  download official Stockfish builds for this OS and CPU.
* Classed errors (`stockfishR_error` plus a specific class; see
  `?stockfishR`).
