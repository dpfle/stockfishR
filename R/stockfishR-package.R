#' stockfishR: drive the Stockfish chess engine from R
#'
#' @description
#' The package is built around one R6 class, [Stockfish], which owns a
#' running engine process and talks to it over UCI (the Universal Chess
#' Interface). Everything else is either a helper that the class uses
#' (parsing what the engine prints, converting move notation) or a
#' convenience built on top of it.
#'
#' A quick tour:
#'
#' * [Stockfish] -- start an engine, set options, set positions, search.
#' * [stockfish_path()] -- find an engine binary on this machine.
#' * [sf_default()] / [sf_set_default()] -- a shared engine that functions
#'   use when you don't pass one explicitly.
#' * [san_to_uci()], [uci_to_san()], [read_pgn_moves()] -- move notation.
#' * [analyse()], [best_move()], [position_eval()], [compare_moves()],
#'   [legal_moves()], [fen_after()] -- function versions of the methods,
#'   using the shared engine.
#' * [analyse_game()], [plot()][plot.sf_review], [game_accuracy()],
#'   [win_pct()] -- game review.
#' * [rank_moves()] -- every legal move scored and ranked at every ply.
#' * [sf_player()], [self_play()], [play_engine()], [as_pgn()],
#'   [write_pgn()] -- playing games and saving them.
#' * [install_stockfish()], [stockfish_installed()] -- getting the engine.
#' * [stockfishR-progress] -- progress bars for long searches, and the
#'   `stockfishR.progress` option that turns them off.
#'
#' The engine is not bundled with the package (it is GPL-3 licensed and
#' platform specific). [install_stockfish()] downloads an official build,
#' or install it yourself and point the package at it with the
#' `STOCKFISH_PATH` environment variable or `options(stockfishR.path =
#' ...)`; see [stockfish_path()].
#'
#' stockfishR is an independent, unofficial package. It is not affiliated
#' with, endorsed by or supported by the Stockfish project or its developers.
#' Report problems with it at <https://github.com/dpfle/stockfishR/issues>.
#'
#' @section Options:
#' R options that change how the package behaves, set with [options()]
#' (e.g. in your `.Rprofile`):
#'
#' | Option                       | Default            | Meaning |
#' |------------------------------|--------------------|---------|
#' | `stockfishR.path`            | unset              | the engine binary; see [stockfish_path()] |
#' | `stockfishR.defaults`        | `list(threads = 1)` | settings the shared engine starts with; see [sf_default()] |
#' | `stockfishR.progress`        | `TRUE`             | show progress bars; see [stockfishR-progress] |
#' | `stockfishR.startup_timeout` | `30`               | seconds to wait for an engine to start, in `Stockfish$new()` and `$restart()` |
#'
#' @section Errors:
#' Errors raised by the package carry the class `stockfishR_error` plus a
#' more specific class, so they can be caught selectively with
#' [tryCatch()]:
#'
#' | Class                        | Raised when                                  |
#' |------------------------------|----------------------------------------------|
#' | `stockfishR_no_engine`       | no engine binary can be found                |
#' | `stockfishR_engine_dead`     | the engine process has exited                |
#' | `stockfishR_timeout`         | the engine didn't answer in time             |
#' | `stockfishR_interrupted`     | a search was interrupted (e.g. Ctrl-C/Esc)   |
#' | `stockfishR_illegal_move`    | a move is illegal or ambiguous               |
#' | `stockfishR_unknown_option`  | a UCI option name isn't recognised           |
#' | `stockfishR_bad_argument`    | an argument has the wrong form               |
#' | `stockfishR_read_only`       | assigning to a read-only field               |
#' | `stockfishR_missing_package` | a suggested package (ggplot2) is needed      |
#' | `stockfishR_no_asset`        | no release build fits this computer          |
#' | `stockfishR_download_failed` | no release build could be installed          |
#' | `stockfishR_install_failed`  | the install directory can't be written       |
#'
#' @keywords internal
#' @importFrom R6 R6Class
#' @importFrom processx process
"_PACKAGE"

# The ggplot2 pronoun used inside ggplot2::aes(), which R CMD
# check would otherwise report as undefined globals.
utils::globalVariables(".data")
