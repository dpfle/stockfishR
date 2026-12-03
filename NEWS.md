# stockfishR (development version)

* Package website at <https://dpfle.github.io/stockfishR>, built with
  pkgdown (`_pkgdown.yml`). It is published by the manual-only `pkgdown`
  workflow (Actions tab > pkgdown > Run workflow).
* Vignettes: 22 short vignettes, one per topic, covering every function
  and argument with examples, output and figures. They are precomputed
  (sources in `vignettes/*.Rmd.orig`, knitted by
  `dev/precompute-vignettes.R` or `./test_fish.sh vignettes`), so building
  the package needs no engine.
* New `sf_example()` lists the example games that come with the package and
  returns their paths. Two games are added: Nakamura vs Carlsen (Speed Chess
  Championship final 2016) and Carlsen vs Nakamura (Magnus Carlsen
  Invitational 2021).
* Engine settings are unified: search limits and engine options are given
  the same way everywhere, flat, by name, in snake_case (`multipv`,
  `skill_level`, `uci_showwdl`), and the rule is the one `print(x, digits =
  3)` follows: an argument to a call applies to that call only; defaults
  change only through a setter.
  * `Stockfish$new()` takes settings as arguments, like the search
    functions: `Stockfish$new(threads = 4, hash = 256, depth = 18,
    skill_level = 10)`, or one unnamed list of them. The `options = list()`
    argument is removed (no alias). `timeout` now only ever means the search
    timeout, a default like any other setting: `Stockfish$new(depth = 30,
    timeout = 600)`. The wait for an engine to start, in `$new()` and
    `$restart()`, comes from the new `stockfishR.startup_timeout` R option
    (30 seconds). `?stockfishR` lists all the package's R options.
  * Every engine carries its own defaults, for search limits as well as
    options: given to `Stockfish$new()`, changed with the new
    `$set_defaults()` (which returns the old values invisibly, for undo) and
    shown by the new `$defaults` field and by `print()`. `$go()`,
    `$analyse()` and `$compare_moves()` use the default limits when given
    none of their own.
  * `sf_options()` now lists and sets the shared engine's defaults
    (`sf_options(...)` is `sf_default()$set_defaults(...)`), instead of
    keeping session settings that applied to whichever engine was used. An
    engine you create keeps its own defaults. Its listing's `session` column
    is now `value`. Precedence is call, then engine default, then the
    function's fallback limit.
  * The `stockfishR.default_options` R option is now `stockfishR.defaults`
    and takes the same snake_case settings, limits included, e.g.
    `options(stockfishR.defaults = list(threads = 1, depth = 18))`.
  * An engine whose option is named like one of the functions' arguments
    (`fen`, `engine`, a search limit, ...) warns at startup, since that
    option can only be set with `$set_option()`. Stockfish has none.
* Renamed, with no aliases for the old names: `analyse_moves()` is now
  `compare_moves()` (and `$analyse_moves()` is `$compare_moves()`), and
  `analyse_move_scores()` is now `rank_moves()`. `compare_moves()` takes the
  candidate moves as one `candidates` argument, in SAN or UCI (mixed is
  fine), instead of separate `san` and `uci` arguments; `fen` and `moves`
  still give the position, as in `analyse_position()`.
* Searches report Stockfish's own win/draw/loss probabilities. The engine
  starts with `UCI_ShowWDL` on (stockfishR's default for that option;
  `uci_showwdl = FALSE` turns it off), and search results have `win`,
  `draw` and `loss` (0 to 1, side to move's view) in place of the per-mille
  `wdl_w`, `wdl_d` and `wdl_l`. `position_eval()` adds the same three
  columns, and `analyse_game()` adds `white_win`, `draw` and `black_win`.
  stockfishR reports the engine's model and never computes its own.
* New `wdl()` extracts those probabilities from a stored result, as `coef()`
  does from a model: one row per line for `analyse_position()`, one row per
  move for `analyse_game()`, from White's view or the mover's (`pov`).
* Game review reports engine output only. Removed, with no aliases:
  `win_pct()` (Lichess's Win% curve), `move_accuracy()`, `game_accuracy()`,
  `classify_move()` (Chess.com's move-class thresholds), and the
  `wp_before`, `wp_after`, `wp_loss`, `accuracy` and `class` columns of
  `analyse_game()`. They are definitions layered on the engine rather than
  engine output, and belong in a separate analysis package. `cp_loss` is
  now the plain difference of the evaluations before and after the move,
  from the mover's view: no longer clipped to ±1000, floored at 0 or set to
  0 for the engine's own move, and `NA` when either side is a mate.
  `summary()` gives `moves`, `engine_moves` (moves that were the engine's
  choice) and `mean_cp_loss` per side; `move_table()` and printing drop the
  classes and the accuracy line. The removed code is in `R/review.R` and
  `tests/testthat/test-review-scoring.R` at tag `v0.1.0`, and in its last
  form at commit 809931f.
* `evaluate()` is now `position_eval()`, a getter named for what it returns
  (pairs with `best_move()`). No alias.
* `analyse_game()` searches the positions backward by default (last to
  first), keeping the hash table between positions, so the earlier
  positions benefit from what was found later. `direction = "forward"`
  searches in game order. Results are in game order either way.
* New aliases: `analyse_fen()` for `analyse_position()` and `analyse_pgn()`
  for `analyse_game()`.
* `plot()` on an `analyse_game()` review draws the engine's evaluation after
  every ply as a bar chart (white bars for White better, black for Black),
  in pawns from White's view, clipped to `cap = 10` with mates at the cap.
  It returns the ggplot. `plot_review()` (the Win% graph with marked
  mistakes) is removed: mistake thresholds are a choice, to come back to.
* The move-ranking heatmap (`plot_move_heatmap()`, `plot_filename()` and
  `plot()` on a `rank_moves()` result) is removed from the package;
  `rank_moves()` itself stays. ggtext, grid and scales are no longer
  suggested.
* `best_move()` returns SAN by default (`notation = "uci"` for UCI). It still
  returns a plain string, so it works in `sapply()`.
* Long searches show a progress bar in interactive sessions, filled in the
  units of the limit (depth, nodes or time) with the live evaluation and
  best move; `analyse_game()` and `rank_moves()` show one bar per game. Turn
  bars off with `progress = FALSE` or `options(stockfishR.progress = FALSE)`
  (see `?stockfishR-progress`).
* The search functions (`analyse()`, `best_move()`, `position_eval()`,
  `compare_moves()`, `analyse_game()`, `rank_moves()`,
  `play_engine()`) now take engine options for a single call. The common
  ones are named arguments: `depth`, `nodes`, `movetime`, `multipv`,
  `threads` and `hash`, default `NULL` (not given). Any other search limit
  or UCI option goes in `...`, e.g. `skill_level = 5`. Option names are
  matched ignoring case, spaces and underscores, and the engine's previous
  values are restored when the call returns.
* New `sf_options()` lists every argument the search functions accept (search
  limits and the engine's UCI options) with its default, and sets session
  defaults, like base R's `options()`: `old <- sf_options(hash = 512,
  multipv = 5)`, then `sf_options(old)` to undo. A per-call argument still
  wins over a session default.
* `analyse()`, `compare_moves()`, `best_move()` and `position_eval()` no longer
  need a search limit: with none given in the call or in `sf_options()` they
  search for `movetime = 1000` (one second). The first time a fallback limit
  is used in a session (this one, `depth = 18` in `analyse_game()` or
  `nodes = 100000` in `play_engine()`), a message says which, and how to
  choose your own. The fallbacks are kept in one internal list and the help
  pages are generated from it.
* `library(stockfishR)` now prints a startup message when no engine can be
  found, pointing to `install_stockfish()`.
* The README installs with `pak::pak("dpfle/stockfishR")`
  (`devtools::install_github()` is deprecated).
* New `print_board()` draws a position as a text diagram in the console, from
  a FEN (no engine needed) or after a list of moves (showing the last move
  and whether the side to move is in check). `flip = TRUE` shows Black's
  side; `as.matrix()` gives the board as an 8 x 8 matrix. Pieces are
  drawn as FEN letters only: chess symbols in Unicode have no fixed width
  and do not line up across fonts and terminals.
* Printing a `Stockfish` object now also draws its current position, and no
  longer shows the path to the engine binary, so printed output can be
  shared without it. The path is in `$path` (`sf_default()$path` for the
  shared engine).
* `install_stockfish()` checks `version` and explains that official builds
  are on GitHub from Stockfish 16 on. Tested installing 16, 17 and the
  latest (19) side by side. Older engines and forks (tested: Stockfish 11,
  Fairy-Stockfish) work when given by path; see "Other engines" in
  `?stockfish_path` and the README.
* `moves` arguments accept SAN as well as UCI: `analyse_position(moves =
  c("e4", "e5", "Nf3"))`, `sf$position(moves = ...)` and so every function
  built on it. UCI-shaped moves are used as they are; the rest are read as
  SAN. Examples and the README now lead with SAN.
* `uninstall_stockfish()` with no version deletes nothing and lists the
  installed versions; `install_stockfish(NULL)` means the latest release.
* `analyse_position()` is the main name for searching a position;
  `analyse()` stays as a shorter name for the same function.
* `$analyse()` and `$compare_moves()` accept UCI options for one call, like
  the function versions: `sf$analyse(depth = 12, multipv = 3)`. The engine's
  previous values are restored when the call returns.
* New `threats()` shows what the opponent threatens: it lets the side to
  move pass (a null move) and searches the position from the opponent's
  side. Takes the same arguments as `analyse()`, e.g. `multipv = 3` for the
  top three threats.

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
