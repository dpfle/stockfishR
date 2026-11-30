# stockfishR (development version)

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
