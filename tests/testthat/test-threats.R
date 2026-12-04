# threats(): search after a null move.

test_that("pass_move() flips the side to move and updates the counters", {
  expect_identical(
    pass_move("rnbqkbnr/pppppppp/8/8/4P3/8/PPPP1PPP/RNBQKBNR b KQkq e3 0 1"),
    "rnbqkbnr/pppppppp/8/8/4P3/8/PPPP1PPP/RNBQKBNR w KQkq - 1 2"
  )
  expect_identical(
    pass_move("4k3/8/8/8/8/8/8/4K3 w - - 7 40"),
    "4k3/8/8/8/8/8/8/4K3 b - - 8 40"
  )
})

test_that("threats() finds the opponent's threat", {
  sf <- local_engine()
  # 1. e4 e5 2. Bc4 Nc6 3. Qh5, Black to move: White threatens Qxf7#
  scholar <- c("e2e4", "e7e5", "f1c4", "b8c6", "d1h5")
  res     <- threats(moves = scholar, depth = 8, engine = sf)
  expect_s3_class(res, "sf_search")
  expect_identical(res$bestmove, "h5f7")
  expect_identical(res$final$san[1], "Qxf7#")
  expect_identical(res$final$score_type[1], "mate")
  expect_identical(res$final$stm[1], "w")
  expect_identical(sf$stm, "w")   # the engine is left in the passed position

  # Several threats, best first; per-call options are restored
  res3 <- threats(moves = scholar, depth = 6, multipv = 3, engine = sf)
  expect_identical(nrow(res3$final), 3L)
  expect_equal(sf$get_option("MultiPV"), 1)
})

test_that("threats() refuses when the side to move is in check", {
  sf <- local_engine()
  expect_error(
    threats(moves = c("e2e4", "f7f6", "d1h5"), depth = 4, engine = sf),
    class = "stockfishR_bad_argument"
  )
})

test_that("pass_move() fills in the fields a short FEN leaves out", {
  expect_identical(pass_move("8/8/8/8/8/8/8/K1k5 w"), "8/8/8/8/8/8/8/K1k5 b - - 1 1")
  expect_identical(pass_move("8/8/8/8/8/8/8/K1k5 b"), "8/8/8/8/8/8/8/K1k5 w - - 1 2")
})
