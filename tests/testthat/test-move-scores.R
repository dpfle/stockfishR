# analyse_move_scores() against a real engine.

test_that("every legal move is scored at every ply, the played one marked", {
  sf <- local_engine()
  sf$set_option("MultiPV", 2)
  ms <- analyse_move_scores(c("e2e4", "e7e5", "g1f3"), depth = 4, engine = sf)

  expect_s3_class(ms, "sf_move_scores")
  expect_identical(unique(ms$ply), 1:3)
  # 20 first moves for each side; then 29 after 1. e4 e5 (White to move)
  expect_identical(as.integer(table(ms$ply)), c(20L, 20L, 29L))
  expect_true(all(ms$n_legal == as.integer(table(ms$ply))[ms$ply]))
  expect_identical(as.integer(tapply(ms$played, ms$ply, sum)), c(1L, 1L, 1L))
  expect_identical(ms$uci[ms$played], c("e2e4", "e7e5", "g1f3"))
  expect_identical(ms$san[ms$played], c("e4", "e5", "Nf3"))
  expect_identical(ms$side[ms$played], c("w", "b", "w"))
  expect_identical(ms$move_no[ms$played], c(1L, 1L, 2L))

  # Ranks run 1..n within each ply, best first, scores non-increasing
  for (p in split(ms, ms$ply)) {
    expect_identical(p$rank, seq_len(nrow(p)))
    cp <- score_to_cp(p$score, p$score_type)
    expect_true(all(diff(cp) <= 0))
  }
  # score_white flips sign for Black
  b <- ms$side == "b"
  expect_equal(ms$score_white[b], -ms$score[b])
  expect_equal(ms$score_white[!b], ms$score[!b])

  # MultiPV is restored
  expect_identical(sf$get_option("MultiPV"), 2)
  expect_identical(attr(ms, "limits"), list(depth = 4))
  expect_output(print(ms), "sf_move_scores")
})

test_that("a low multipv warns about moves left out; no limit is an error", {
  sf <- local_engine()
  expect_warning(
    ms <- analyse_move_scores("e2e4", multipv = 5, depth = 3, engine = sf),
    "5 of 20 legal moves"
  )
  expect_equal(nrow(ms), 5)
  expect_identical(sf$get_option("MultiPV"), 1)
  expect_error(analyse_move_scores("e2e4", engine = sf), class = "stockfishR_bad_argument")
})

test_that("a PGN's tags are kept for the plot titles", {
  sf  <- local_engine()
  pgn <- system.file("extdata", "opera-game.pgn", package = "stockfishR")
  g   <- read_pgn_moves(pgn, engine = sf)
  g$san <- g$san[1:4]
  g$uci <- g$uci[1:4]
  ms  <- analyse_move_scores(g, depth = 2, engine = sf)
  expect_identical(attr(ms, "headers")[["White"]], "Paul Morphy")

  skip_if_not_installed("ggplot2")
  p <- plot_move_heatmap(ms)
  expect_no_error(ggplot2::ggplot_build(p))
})
