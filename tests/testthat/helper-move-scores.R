# A small hand-made sf_move_scores, so the heatmap can be tested without an
# engine. Two plies: White has 3 moves (played the 2nd best), Black has 2
# (one of which mates, played the other, which allows mate).
toy_move_scores <- function(headers = c(White = "Ann", Black = "Bob")) {
  structure(
    data.frame(
      ply         = c(1L, 1L, 1L, 2L, 2L),
      move_no     = c(1L, 1L, 1L, 1L, 1L),
      side        = c("w", "w", "w", "b", "b"),
      fen         = "fen",
      n_legal     = c(3L, 3L, 3L, 2L, 2L),
      rank        = c(1L, 2L, 3L, 1L, 2L),
      uci         = c("e2e4", "d2d4", "g2g4", "d8h4", "a7a6"),
      san         = c("e4", "d4", "g4", "Qh4#", "a6"),
      played      = c(FALSE, TRUE, FALSE, FALSE, TRUE),
      score_type  = c("cp", "cp", "cp", "mate", "mate"),
      score       = c(40, 20, -500, 1, -3),
      score_white = c(40, 20, -500, -1, 3),
      depth       = 5L,
      seldepth    = 7L,
      nodes       = c(8000, 8000, 8000, 4000, 4000),
      stringsAsFactors = FALSE
    ),
    headers   = headers,
    start_fen = NULL,
    engine    = "Stockfish 99",
    limits    = list(depth = 5),
    class     = c("sf_move_scores", "data.frame")
  )
}
