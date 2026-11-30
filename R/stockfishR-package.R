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
#'
#' The engine is not bundled with the package (it is GPL-3 licensed and
#' platform specific). Install it separately and point the package at it
#' with the `STOCKFISH_PATH` environment variable or
#' `options(stockfishR.path = ...)`; see [stockfish_path()].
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
#'
#' @keywords internal
#' @importFrom R6 R6Class
#' @importFrom processx process
"_PACKAGE"
