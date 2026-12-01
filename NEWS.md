# stockfishR (development version)

* The search functions (`analyse()`, `best_move()`, `evaluate()`,
  `analyse_moves()`, `analyse_game()`, `analyse_move_scores()`,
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
* New `sf_board()` draws a position as a text diagram in the console, from
  a FEN (no engine needed) or after a list of moves (showing the last move
  and whether the side to move is in check). `flip = TRUE` shows Black's
  side and `pieces = "unicode"` uses chess symbols; `as.matrix()` gives the
  board as an 8 x 8 matrix.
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
