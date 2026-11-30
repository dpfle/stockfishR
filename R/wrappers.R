# Function-style wrappers over the Stockfish methods.
#
# `sf$analyse(...)` is the natural call when you hold an engine object, but
# in a script or a pipeline it's nicer to write `analyse(...)` and let the
# shared default engine do the work. Every wrapper here
#
#   * takes the position first (`fen`, `moves`), the search limits and any
#     per-call engine options in `...`, and `engine = sf_default()` last, so
#     the engine is only ever passed by name;
#   * sorts `...` with split_engine_args() and applies the options with
#     local_engine_options() (both in engine-args.R), then does nothing but
#     call the matching method, so the method's documentation is the
#     reference for behaviour.
#
# Note that the wrappers set the engine's position, exactly as the methods
# do: after `analyse(moves = m)` the engine is in the position after `m`.

#' Search a position
#'
#' @description
#' Function-style versions of the [Stockfish] search methods, using the
#' shared engine from [sf_default()] unless another is passed:
#'
#' * `analyse()` calls `engine$analyse()`: set a position and search it.
#' * `analyse_moves()` calls `engine$analyse_moves()`: score a set of
#'   candidate moves in one position.
#' * `best_move()` returns just the engine's chosen move.
#' * `evaluate()` returns the score of the position as a one-row data frame.
#'
#' @param fen FEN of the starting position, or `NULL` for the standard
#'   starting position.
#' @param moves Moves played from `fen`, in UCI notation (e.g.
#'   `c("e2e4", "e7e5")`). Convert SAN with [san_to_uci()].
#' @param ... Search limits and engine options, by name.
#'
#'   * Search limits are passed to `$go()`: at least one of `depth`,
#'     `nodes`, `movetime` (milliseconds) or `mate`, and optionally
#'     `searchmoves` and `timeout`.
#'   * Anything else is a UCI option for this call only, e.g. `multipv = 3`
#'     for three lines, `threads = 4` or `hash = 256`. See
#'     [engine_options()] for the list and how names are matched. The
#'     engine's previous values are restored when the call returns.
#' @param engine A [Stockfish] object. Defaults to the shared engine from
#'   [sf_default()].
#' @return
#' * `analyse()`, `analyse_moves()`: an [sf_search] object.
#' * `best_move()`: a single string, the best move in UCI or SAN, or `NA`
#'   when there is none (checkmate or stalemate).
#' * `evaluate()`: a one-row data frame with the side to move (`stm`), the
#'   score from the side to move's view (`score_type`, `score`), the same
#'   score from White's view (`score_white`), the search `depth`, the best
#'   move (`bestmove`, UCI) and the position's `fen`.
#' @seealso [legal_moves()] and [fen_after()] for position queries.
#' @export
#' @examples
#' if (!is.na(stockfish_path(required = FALSE))) {
#'   ruy <- c("e2e4", "e7e5", "g1f3", "b8c6", "f1b5")
#'   analyse(moves = ruy, depth = 12)
#'   analyse(moves = ruy, depth = 12, multipv = 3)   # top three lines
#'   best_move(moves = ruy, depth = 12, notation = "san")
#'   evaluate(moves = ruy, depth = 12)
#'   analyse_moves(san = c("a6", "Nf6", "f5"), moves = ruy, depth = 10)
#' }
analyse <- function(fen = NULL, moves = character(), ..., engine = sf_default()) {
  args <- split_engine_args(engine, list(...))
  local_engine_options(engine, args$options)
  do.call(engine$analyse, c(list(fen = fen, moves = moves), args$limits))
}

#' @rdname analyse
#' @param san,uci Candidate moves for `analyse_moves()`, as SAN or as UCI
#'   (give one, not both). Each is an alternative from the same position.
#' @param include_best Whether `analyse_moves()` adds the engine's own best
#'   move to the candidates, so `score_gap` is measured against it.
#'   (`analyse_moves()` sets `MultiPV` itself, to the number of candidates,
#'   so a `multipv` passed to it is overridden.)
#' @export
analyse_moves <- function(
  san          = NULL,
  uci          = NULL,
  fen          = NULL,
  moves        = character(),
  include_best = TRUE,
  ...,
  engine       = sf_default()
) {
  args <- split_engine_args(engine, list(...))
  local_engine_options(engine, args$options)
  do.call(
    engine$analyse_moves,
    c(
      list(
        san          = san,
        uci          = uci,
        fen          = fen,
        moves        = moves,
        include_best = include_best
      ),
      args$limits
    )
  )
}

#' @rdname analyse
#' @param notation `"uci"` (the default) or `"san"`.
#' @export
best_move <- function(
  fen      = NULL,
  moves    = character(),
  ...,
  notation = c("uci", "san"),
  engine   = sf_default()
) {
  notation <- match.arg(notation)
  res      <- analyse(fen = fen, moves = moves, ..., engine = engine)
  if (identical(res$bestmove, "(none)")) return(NA_character_)
  if (notation == "uci") return(res$bestmove)

  # `final$san` already holds each line's first move in SAN. The best move
  # is normally the first line's, but look it up by value to be safe.
  hit <- match(res$bestmove, res$final$move)
  if (!is.na(hit)) return(res$final$san[hit])
  uci_to_san(res$bestmove, fen = fen, moves = moves, engine = engine)
}

#' @rdname analyse
#' @export
evaluate <- function(fen = NULL, moves = character(), ..., engine = sf_default()) {
  res <- analyse(fen = fen, moves = moves, ..., engine = engine)
  top <- res$final[1L, , drop = FALSE]
  data.frame(
    stm              = engine$stm,
    score_type       = top$score_type,
    score            = top$score,
    score_white      = top$score_white,
    depth            = top$depth,
    bestmove         = res$bestmove,
    fen              = engine$fen,
    stringsAsFactors = FALSE
  )
}

#' Query a position
#'
#' @description
#' Small questions about a position, answered by the engine's own move
#' generator:
#'
#' * `legal_moves()` lists the legal moves.
#' * `in_check()` says whether the side to move is in check.
#' * `fen_after()` gives the FEN reached after playing `moves` from `fen`,
#'   which also checks that every move is legal.
#' * `side_to_move()` gives `"w"` or `"b"`.
#'
#' Each sets the engine's position to `fen` + `moves`.
#'
#' @inheritParams analyse
#' @param notation `"uci"` (the default) or `"san"`, for `legal_moves()`.
#' @return `legal_moves()`: a character vector (empty at checkmate or
#'   stalemate). `in_check()`: `TRUE` or `FALSE`. `fen_after()`: a FEN
#'   string. `side_to_move()`: `"w"` or `"b"`.
#' @export
#' @examples
#' if (!is.na(stockfish_path(required = FALSE))) {
#'   legal_moves()                              # the 20 first moves
#'   legal_moves(moves = "e2e4", notation = "san")
#'   fools_mate <- c("f2f3", "e7e5", "g2g4", "d8h4")
#'   in_check(moves = fools_mate)               # TRUE
#'   legal_moves(moves = fools_mate)            # none: it's mate
#'   fen_after(c("e2e4", "c7c5"))
#' }
legal_moves <- function(
  fen      = NULL,
  moves    = character(),
  notation = c("uci", "san"),
  engine   = sf_default()
) {
  notation <- match.arg(notation)
  engine$position(fen = fen, moves = moves)
  uci <- engine$legal_moves()
  if (notation == "uci" || !length(uci)) return(uci)
  uci_to_san(uci, fen = fen, moves = moves, sequence = FALSE, engine = engine)
}

#' @rdname legal_moves
#' @export
in_check <- function(fen = NULL, moves = character(), engine = sf_default()) {
  engine$position(fen = fen, moves = moves)
  engine$in_check()
}

#' @rdname legal_moves
#' @export
fen_after <- function(moves = character(), fen = NULL, engine = sf_default()) {
  engine$position(fen = fen, moves = moves)
  engine$fen
}

#' @rdname legal_moves
#' @export
side_to_move <- function(fen = NULL, moves = character(), engine = sf_default()) {
  engine$position(fen = fen, moves = moves)
  engine$stm
}
