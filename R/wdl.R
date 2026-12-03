# wdl(): pull the engine's win/draw/loss probabilities out of a result, as
# coef() does for a model. Nothing is searched or computed here; the values
# are the ones the engine printed, stored when the result was made.

#' The engine's win/draw/loss probabilities from a result
#'
#' @description
#' Extracts the win/draw/loss probabilities that Stockfish reported, from a
#' result you already have, the way [coef()] extracts coefficients from a
#' fitted model. It doesn't search or compute anything: the values are the
#' engine's own (see "Win, draw and loss" in [sf_search]), stored when the
#' result was made.
#'
#' * From [analyse_position()] (an [sf_search]): one row per line reported
#'   (one unless `multipv` > 1), best first.
#' * From [analyse_game()] (an `sf_review`): one row per move, the
#'   probabilities in the position after it. The starting position's are in
#'   `attr(review, "start_eval")`.
#'
#' Keep the result and extract from it, `search <- analyse(...)` then
#' `wdl(search)`, rather than `wdl(analyse(...))`, which throws the rest of the
#' analysis away.
#'
#' @param x A result: an `sf_search` from [analyse_position()] (or the
#'   `Stockfish` methods), or an `sf_review` from [analyse_game()].
#' @param pov Point of view. `"white"` (the default) gives White's chances:
#'   columns `white_win`, `draw`, `black_win`. `"mover"` gives `win`,
#'   `draw` and `loss` for the player concerned: for a position, the side
#'   to move; for a game, the player who made the move.
#' @param ... Not used.
#' @return A data frame of probabilities between 0 and 1, `NA` where the
#'   engine didn't report them. For a position, it also has columns
#'   `multipv`, `move` (UCI) and `san`; for a game, `ply`, `move_no`, `side`
#'   and `san`.
#' @seealso [sf_search], [analyse_game()].
#' @export
#' @examples
#' if (!is.na(stockfish_path(required = FALSE))) {
#'   search <- analyse_position(moves = c("e4", "e5", "Nf3"), depth = 12, multipv = 3)
#'   wdl(search)                  # White's view, one row per line
#'   wdl(search, pov = "mover")   # Black (to move)'s view
#'
#'   pgn    <- system.file("extdata", "opera-game.pgn", package = "stockfishR")
#'   review <- analyse_game(pgn, depth = 10)
#'   wdl(review)                  # one row per move
#' }
wdl <- function(x, pov = c("white", "mover"), ...) {
  UseMethod("wdl")
}

#' @rdname wdl
#' @export
wdl.sf_search <- function(x, pov = c("white", "mover"), ...) {
  pov <- match.arg(pov)
  f   <- x$final
  # `win`/`loss` are the side to move's; flip them for Black to move
  flip <- pov == "white" & f$stm == "b"
  win  <- ifelse(flip, f$loss, f$win)
  loss <- ifelse(flip, f$win, f$loss)
  out  <- data.frame(
    multipv          = f$multipv,
    move             = f$move,
    san              = if (is.null(f$san)) rep(NA_character_, nrow(f)) else f$san,
    stringsAsFactors = FALSE
  )
  bind_wdl(out, win, f$draw, loss, pov)
}

#' @rdname wdl
#' @export
wdl.sf_review <- function(x, pov = c("white", "mover"), ...) {
  pov <- match.arg(pov)
  r   <- as.data.frame(unclass(x), stringsAsFactors = FALSE)
  # Stored from White's view; the mover's view flips Black's moves
  flip <- pov == "mover" & r$side == "b"
  win  <- ifelse(flip, r$black_win, r$white_win)
  loss <- ifelse(flip, r$white_win, r$black_win)
  out  <- r[c("ply", "move_no", "side", "san")]
  bind_wdl(out, win, r$draw, loss, pov)
}

#' @export
wdl.default <- function(x, ...) {
  sf_abort(
    "wdl() needs a result from analyse_position() or analyse_game(), not ",
    class(x)[1], ".",
    class = "stockfishR_bad_argument"
  )
}

# Add the three probability columns, named for the point of view.
bind_wdl <- function(out, win, draw, loss, pov) {
  nm <- if (pov == "white") c("white_win", "draw", "black_win") else c("win", "draw", "loss")
  out[[nm[1]]] <- win
  out[[nm[2]]] <- draw
  out[[nm[3]]] <- loss
  rownames(out) <- NULL
  out
}
