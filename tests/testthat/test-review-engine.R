# analyse_game() and its plot() method against a real engine.

opera_pgn <- function() system.file("extdata", "opera-game.pgn", package = "stockfishR")

test_that("analyse_game() returns one tidy row per move", {
  sf <- local_engine()
  rv <- analyse_game(opera_pgn(), depth = 6, engine = sf)

  expect_s3_class(rv, "sf_review")
  expect_equal(nrow(rv), 33)
  expect_named(
    rv,
    c(
      "ply", "move_no", "side", "san", "uci", "best_uci", "best_san", "eval", "mate",
      "white_win", "draw", "black_win", "wp_before", "wp_after", "wp_loss", "cp_loss", "accuracy", "class"
    )
  )
  expect_identical(rv$ply, 1:33)
  expect_identical(rv$side, rep_len(c("w", "b"), 33))
  expect_identical(rv$move_no, (0:32) %/% 2L + 1L)
  expect_identical(rv$uci, opera_game_uci)
  expect_identical(rv$san[33], "Rd8#")

  # Win% is chained: each move starts where the last ended
  expect_equal(rv$wp_before[-1], rv$wp_after[-33])
  expect_true(all(rv$wp_loss >= 0 & rv$wp_loss <= 100))
  expect_true(all(rv$cp_loss >= 0 & rv$cp_loss <= 2000))
  expect_true(all(rv$accuracy >= 0 & rv$accuracy <= 100))
  expect_true(all(rv$class %in% c("best", "excellent", "good", "inaccuracy", "mistake", "blunder")))

  # The final move is mate: mate 0, White's Win% 100, counted as best
  expect_identical(rv$mate[33], 0)
  expect_equal(rv$wp_after[33], 100)
  expect_identical(rv$class[33], "best")
  # The engine's WDL, from White's view: sums to 1, and White has won
  # after the mate
  if ("UCI_ShowWDL" %in% sf$options$name) {
    wdl <- rv$white_win + rv$draw + rv$black_win
    expect_equal(wdl, rep(1, 33), tolerance = 0.002)
    expect_equal(rv$white_win[33], 1)
    expect_named(attr(rv, "start_eval"), c("cp", "mate", "white_win", "draw", "black_win"))
  }
  # Engine's own moves count as no loss
  same <- rv$uci == rv$best_uci
  expect_true(all(rv$wp_loss[same] == 0 & rv$accuracy[same] == 100))

  expect_identical(attr(rv, "headers")[["White"]], "Paul Morphy")
  expect_identical(attr(rv, "limits"), list(depth = 6))
  expect_match(attr(rv, "engine"), "Stockfish")
  expect_output(print(rv), "Paul Morphy vs")
  expect_s3_class(summary(rv), "summary.sf_review")
})

test_that("analyse_game() takes UCI moves, a game list, and a FEN start", {
  sf <- local_engine()

  rv <- analyse_game(c("e2e4", "e7e5", "d1h5"), depth = 4, engine = sf)
  expect_identical(rv$san, c("e4", "e5", "Qh5"))

  game <- read_pgn_moves(opera_pgn(), engine = sf)
  rv2  <- analyse_game(game, nodes = 2000, engine = sf)
  expect_equal(nrow(rv2), 33)
  expect_identical(attr(rv2, "limits"), list(nodes = 2000))

  # From a position with Black to move at move 20: numbering follows the FEN
  fen <- "6k1/5ppp/8/8/8/8/r4PPP/6K1 b - - 0 20"
  rv3 <- analyse_game(c("a2a1"), fen = fen, depth = 4, engine = sf)
  expect_identical(rv3$side, "b")
  expect_identical(rv3$move_no, 20L)
  expect_identical(rv3$san, "Ra1#")
  expect_identical(rv3$class, "best")
  expect_equal(rv3$wp_after, 0)
})

test_that("analyse_game() takes SAN moves, mixed SAN/UCI, and PGN text", {
  sf <- local_engine()

  rv <- analyse_game(c("e4", "e5", "Ke2"), depth = 4, engine = sf)
  expect_identical(rv$uci, c("e2e4", "e7e5", "e1e2"))
  expect_identical(rv$san, c("e4", "e5", "Ke2"))

  rv2 <- analyse_game(c("e4", "e7e5", "Qh5"), depth = 4, engine = sf)
  expect_identical(rv2$san, c("e4", "e5", "Qh5"))

  # One string of movetext is PGN, not a move
  rv3 <- analyse_game("1. e4 e5 2. Ke2", depth = 4, engine = sf)
  expect_identical(rv3$uci, c("e2e4", "e7e5", "e1e2"))

  # A single move is a move, even with a check mark
  rv4 <- analyse_game("e4", depth = 4, engine = sf)
  expect_identical(rv4$san, "e4")
})

test_that("is_move_token() tells moves from PGN text and paths", {
  moves <- c("e4", "e2e4", "Nf3", "exd5", "O-O", "O-O-O", "0-0", "e8=Q+", "Qh4#", "Nbd7", "R1a3", "Nf3!?", "e7e8q")
  expect_true(all(is_move_token(moves)))
  not <- c("1. e4 e5", "game.pgn", "[Event \"x\"]", "~/games/opera.pgn", "1-0", "", NA)
  expect_false(any(is_move_token(not)))
})

test_that("analyse_game() reports an illegal move", {
  sf <- local_engine()
  expect_error(
    analyse_game(c("e2e4", "e2e4"), depth = 2, engine = sf),
    class = "stockfishR_error"
  )
})

test_that("plot() on a review builds a ggplot bar chart", {
  skip_if_not_installed("ggplot2")
  sf <- local_engine()
  rv <- analyse_game(opera_pgn(), depth = 4, engine = sf)

  p <- plot(rv)
  expect_s3_class(p, "ggplot")
  expect_no_error(ggplot2::ggplot_build(p))
  expect_identical(p$labels$title, "Paul Morphy vs Duke Karl / Count Isouard")
  expect_match(p$labels$caption, sf$id, fixed = TRUE)   # the binary's own name
  expect_match(p$labels$caption, "depth 4")
  expect_match(p$labels$caption, "median [0-9.]+[KMG]? nodes per move")
  expect_length(attr(rv, "nodes"), nrow(rv) + 1)
  expect_identical(p$scales$get_scales("x")$name, "Move")
  expect_equal(nrow(p$data), nrow(rv))

  expect_no_error(ggplot2::ggplot_build(plot(rv, cap = 5)))
  expect_error(plot(rv, cap = -1), class = "stockfishR_bad_argument")
})

test_that("analyse_game() searches backward by default, reproducibly", {
  sf <- local_engine()
  mv <- c("e4", "e5", "Nf3", "Nc6", "Bb5")

  b1 <- analyse_game(mv, nodes = 5000, engine = sf)
  b2 <- analyse_game(mv, nodes = 5000, engine = sf)
  f  <- analyse_game(mv, nodes = 5000, direction = "forward", engine = sf)

  expect_identical(attr(b1, "direction"), "backward")
  expect_identical(attr(f, "direction"), "forward")
  expect_identical(b1$san, mv)                       # game order either way
  expect_identical(f$san, mv)
  expect_identical(b1$eval, b2$eval)                 # same direction, same result
  expect_identical(attr(b1, "nodes"), attr(b2, "nodes"))
  expect_error(analyse_game(mv, depth = 2, direction = "sideways", engine = sf), "should be one of")
})
