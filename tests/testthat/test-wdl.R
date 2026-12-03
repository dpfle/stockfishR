# wdl(): extracting the engine's win/draw/loss from stored results.

test_that("wdl() on a position gives one row per line, either point of view", {
  res <- structure(
    list(
      bestmove = "b8c6",
      final    = data.frame(
        multipv          = 1:2,
        move             = c("b8c6", "g8f6"),
        san              = c("Nc6", "Nf6"),
        stm              = "b",
        win              = c(0.01, 0.00),
        draw             = c(0.90, 0.85),
        loss             = c(0.09, 0.15),
        stringsAsFactors = FALSE
      )
    ),
    class = "sf_search"
  )
  w <- wdl(res)
  expect_named(w, c("multipv", "move", "san", "white_win", "draw", "black_win"))
  expect_equal(w$white_win, c(0.09, 0.15))   # Black to move: flipped
  expect_equal(w$black_win, c(0.01, 0.00))

  m <- wdl(res, pov = "mover")
  expect_named(m, c("multipv", "move", "san", "win", "draw", "loss"))
  expect_equal(m$win, c(0.01, 0.00))
  expect_error(wdl(res, pov = "black"), "should be one of")
})

test_that("wdl() on a game gives one row per move, the mover's view flips Black", {
  rv <- structure(
    data.frame(
      ply              = 1:3,
      move_no          = c(1L, 1L, 2L),
      side             = c("w", "b", "w"),
      san              = c("e4", "e5", "Nf3"),
      white_win        = c(0.10, 0.20, 0.15),
      draw             = c(0.88, 0.79, 0.84),
      black_win        = c(0.02, 0.01, 0.01),
      stringsAsFactors = FALSE
    ),
    class = c("sf_review", "data.frame")
  )
  w <- wdl(rv)
  expect_named(w, c("ply", "move_no", "side", "san", "white_win", "draw", "black_win"))
  expect_equal(w$white_win, rv$white_win)

  m <- wdl(rv, pov = "mover")
  expect_equal(m$win, c(0.10, 0.01, 0.15))
  expect_equal(m$loss, c(0.02, 0.20, 0.01))
  expect_equal(m$draw, rv$draw)
})

test_that("wdl() refuses other objects", {
  expect_error(wdl(1:3), class = "stockfishR_bad_argument")
})

test_that("wdl() matches what the engine reported", {
  sf  <- local_engine()
  if (!"UCI_ShowWDL" %in% sf$options$name) skip("Engine has no UCI_ShowWDL")
  res <- sf$analyse(moves = "e2e4", depth = 6, multipv = 2)
  w   <- wdl(res)
  expect_equal(nrow(w), 2)
  expect_equal(w$black_win, res$final$win)   # Black to move
  expect_equal(wdl(res, pov = "mover")$win, res$final$win)
})
