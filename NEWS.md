# stockfishR (development version)

* Renamed, with no aliases for the old names: `analyse_moves()` is now
  `compare_moves()` (and `$analyse_moves()` is `$compare_moves()`), and
  `analyse_move_scores()` is now `rank_moves()`. `compare_moves()` takes the
  candidate moves as one `candidates` argument, in SAN or UCI (mixed is
  fine), instead of separate `san` and `uci` arguments; `fen` and `moves`
  still give the position, as in `analyse_position()`.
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
  side and `pieces = "unicode"` uses chess symbols; `as.matrix()` gives the
  board as an 8 x 8 matrix.
* Printing a `Stockfish` object now also draws its current position.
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
