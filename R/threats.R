# What is the opponent threatening? The "null move" trick: let the side to
# move pass, and search the position from the opponent's side. Whatever the
# engine would play there is the threat: the move to watch for (or to
# prevent) before choosing one's own. Club players ask this question every
# move, and engines answer it cheaply.

#' What the opponent threatens
#'
#' @description
#' `threats()` lets the side to move pass (a "null move") and searches the
#' resulting position, so the lines it returns are what the *opponent*
#' would play if it were their turn: their threats. With `multipv` > 1 you
#' get the top few threats, best first.
#'
#' Compare the score with [position_eval()] on the real position to see how
#' much a threat matters: a threat that wins material or mates shows up as
#' a large score for the opponent, while a quiet position gives a score
#' close to the real evaluation.
#'
#' Passing is not legal chess, so the side to move must not be in check
#' (the opponent could then capture the king). The en passant square is
#' cleared, since it lapses when a move is passed. Afterwards the engine is
#' in the passed position.
#'
#' @inheritParams analyse_position
#' @return An [sf_search] object for the position after the pass. Its
#'   `final` lines are the opponent's threats: `san` is the threatening
#'   move, `pv` the line, and `score` is from the opponent's point of view
#'   (`score_white` from White's, as usual).
#' @seealso [position_eval()] for the position as it stands.
#' @export
#' @examplesIf !is.na(stockfish_path(required = FALSE))
#' # 1. e4 e5 2. Bc4 Nc6 3. Qh5: White threatens Qxf7#
#' scholar <- c("e4", "e5", "Bc4", "Nc6", "Qh5")
#' threats(moves = scholar, depth = 10)
#' threats(moves = scholar, depth = 10, multipv = 3)$final[c("san", "score_type", "score")]
threats <- function(
  fen      = NULL,
  moves    = character(),
  depth    = NULL,
  nodes    = NULL,
  movetime = NULL,
  multipv  = NULL,
  threads  = NULL,
  hash     = NULL,
  ...,
  progress = getOption("stockfishR.progress", TRUE),
  engine   = sf_default()
) {
  args <- engine_args(engine, ...)
  engine$position(fen = fen, moves = moves)
  if (engine$in_check()) {
    sf_abort(
      "The side to move is in check, so it can't pass. ",
      "The threat is already on the board: see legal_moves().",
      class = "stockfishR_bad_argument"
    )
  }
  search_position(engine, pass_move(engine$fen), character(), args, "threats", progress)
}

# The FEN after the side to move passes: the other side to move, no en
# passant square, the halfmove clock one higher and, after Black passes,
# the next move number. `fen` is normally a full six-field FEN, as the
# engine reports it; missing fields get their usual defaults.
pass_move <- function(fen) {
  f        <- strsplit(trimws(fen), " +")[[1]]
  f        <- c(f, c("", "w", "-", "-", "0", "1")[-seq_along(f)])[1:6]
  black    <- identical(f[2], "b")
  halfmove <- suppressWarnings(as.integer(f[5]))
  fullmove <- suppressWarnings(as.integer(f[6]))
  if (is.na(halfmove)) halfmove <- 0L
  if (is.na(fullmove) || fullmove < 1L) fullmove <- 1L

  f[2] <- if (black) "w" else "b"
  f[4] <- "-"
  f[5] <- as.character(halfmove + 1L)
  f[6] <- as.character(fullmove + as.integer(black))
  paste(f[1:6], collapse = " ")
}
