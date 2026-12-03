# Game-review helpers that need no engine: score_to_cp(), the summaries,
# printing and formatting.

test_that("score_to_cp() ranks mates above every cp score, faster first", {
  s <- score_to_cp(c(900, 3, 1, -2, -5, -900), c("cp", "mate", "mate", "mate", "mate", "cp"))
  # mate in 1, mate in 3, +900, -900, mated in 5, mated in 2
  expect_identical(order(s, decreasing = TRUE), c(3L, 2L, 1L, 6L, 5L, 4L))
  expect_true(s[3] > s[2])          # mate in 1 beats mate in 3
  expect_true(s[4] < s[6])          # being mated is worse than -900
  expect_equal(score_to_cp(1, "mate", mate_cp = 100), 99)
})

test_that("score_to_cp() puts mate 0 (side to move is mated) at the bottom", {
  s <- score_to_cp(c(0, -1, -900), c("mate", "mate", "cp"))
  expect_equal(s[1], -10000)
  expect_true(all(s[1] < s[-1]))
  expect_equal(score_to_cp(0, "mate", mate_cp = 100), -100)
  expect_equal(score_to_cp(0, "cp"), 0)   # a level cp score stays 0
})

# A hand-made review: 1. e4 e5 2. Qh5 Nc6 3. Bc4 Nf6 4. Qxf7#
toy_review <- function() {
  structure(
    data.frame(
      ply      = 1:7,
      move_no  = c(1, 1, 2, 2, 3, 3, 4),
      side     = c("w", "b", "w", "b", "w", "b", "w"),
      san      = c("e4", "e5", "Qh5", "Nc6", "Bc4", "Nf6", "Qxf7#"),
      uci      = c("e2e4", "e7e5", "d1h5", "b8c6", "f1c4", "g8f6", "h5f7"),
      best_uci = c("e2e4", "e7e5", "g1f3", "b8c6", "f1c4", "d8e7", "h5f7"),
      eval     = c(0.3, 0.3, 0.1, 0.2, 0.2, NA, NA),
      mate     = c(NA, NA, NA, NA, NA, 1, 0),
      cp_loss  = c(-5, 0, 20, -10, 0, NA, NA),
      stringsAsFactors = FALSE
    ),
    headers = c(White = "A", Black = "B"),
    class   = c("sf_review", "data.frame")
  )
}

test_that("move_table() pairs moves by number", {
  mt <- move_table(toy_review())
  expect_identical(mt$move, c(1, 2, 3, 4))
  expect_identical(mt$white, c("e4", "Qh5", "Bc4", "Qxf7#"))
  expect_identical(mt$black, c("e5", "Nc6", "Nf6", NA))
  expect_identical(mt$w_eval, c("+0.30", "+0.10", "+0.20", "#"))
  expect_identical(mt$b_eval[3], "M+1")
})

test_that("summary() gives moves, engine moves and mean cp_loss per side", {
  s <- summary(toy_review())
  expect_s3_class(s, "summary.sf_review")
  expect_named(s, c("side", "moves", "engine_moves", "mean_cp_loss"))
  expect_identical(s$side, c("white", "black"))
  expect_identical(s$moves, c(4L, 3L))
  expect_identical(s$engine_moves, c(3L, 2L))
  expect_equal(s$mean_cp_loss, c(5, -5))   # NA (mates) left out
  expect_output(print(s), "mean_cp_loss")
})

test_that("printing shows the move table, or the data frame for a subset", {
  rv <- toy_review()
  expect_output(print(rv), "A vs B")
  expect_output(print(rv[, c("ply", "san")]), "Qxf7#")
})

test_that("format_eval() and fen_move_numbers() format as in PGN", {
  expect_identical(format_eval(c(0.5, -1.25, NA, NA), c(NA, NA, -3, 0)), c("+0.50", "-1.25", "M-3", "#"))
  expect_identical(fen_move_numbers(NULL, 5), c(1L, 1L, 2L, 2L, 3L))
  # From a position with Black to move at move 12
  expect_identical(
    fen_move_numbers("8/8/8/8/8/8/8/K1k5 b - - 0 12", 3),
    c(12L, 13L, 13L)
  )
})

test_that("as_game() rejects what it can't read", {
  expect_error(as_game(list(a = 1), engine = NULL), class = "stockfishR_bad_argument")
  expect_error(as_game(42, engine = NULL), class = "stockfishR_bad_argument")
  g <- as_game(list(san = "e4", uci = "e2e4"), fen = NULL, engine = NULL)
  expect_identical(g$headers, character())
})

test_that("review_bars() gives pawns from White's view, capped, mates at the cap", {
  rv <- structure(
    data.frame(
      ply     = 1:5,
      move_no = c(1, 1, 2, 2, 3),
      side    = c("w", "b", "w", "b", "w"),
      eval    = c(0.3, -1.5, 14.2, NA, NA),
      mate    = c(NA, NA, NA, -2, 0)
    ),
    class = c("sf_review", "data.frame")
  )
  b <- review_bars(rv, cap = 10)
  expect_equal(b$eval, c(0.3, -1.5, 10, -10, 10))   # Black mates in 2; White just mated
  expect_identical(b$white, c(TRUE, FALSE, TRUE, FALSE, TRUE))
  expect_equal(review_bars(rv, cap = 1)$eval, c(0.3, -1, 1, -1, 1))
})

test_that("plot() needs ggplot2", {
  local_mocked_bindings(has_package = function(pkg) FALSE)
  rv <- structure(data.frame(ply = 1, side = "w", eval = 0, mate = NA), class = c("sf_review", "data.frame"))
  expect_error(plot(rv), class = "stockfishR_missing_package")
})

test_that("move_breaks() labels White's plies by move number", {
  bars <- data.frame(ply = 1:6, move_no = c(1, 1, 2, 2, 3, 3))
  b    <- move_breaks(bars)
  expect_true(all(b %in% c(1, 3, 5)))   # White's plies only
  # A game starting with Black to move: the first ply is still labelled
  bars2 <- data.frame(ply = 1:3, move_no = c(20, 21, 21))
  expect_true(all(move_breaks(bars2) %in% c(1, 2)))
})

test_that("review_caption() names engine, limits and median nodes", {
  rv <- structure(
    data.frame(ply = 1),
    engine = "Stockfish 17.1",
    limits = list(depth = 18),
    nodes  = c(1.2e6, 1.6e6, NA),
    class  = c("sf_review", "data.frame")
  )
  expect_identical(review_caption(rv), "Stockfish 17.1 | depth 18 | median 1.4M nodes per move")
})
