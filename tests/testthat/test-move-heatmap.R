# plot_move_heatmap() and its helpers, on hand-made data (no engine).

test_that("heatmap_tiles() stacks each ply's moves best to worst", {
  t <- heatmap_tiles(toy_move_scores(), fill = "loss", order = "rank", clamp = 300)
  w <- t[t$ply == 1, ]
  expect_equal(w$ymax, c(1, 2 / 3, 1 / 3))
  expect_equal(w$ymin, c(2 / 3, 1 / 3, 0))
  expect_equal(w$value, c(0, 20, 540))                    # cp lost vs best
  expect_identical(w$played_san, rep("d4", 3))
  expect_identical(t$mate[t$ply == 2], c("Forces mate", "Allows mate"))

  win <- heatmap_tiles(toy_move_scores(), fill = "win", order = "rank", clamp = 300)
  expect_equal(win$value[1:3], win_pct(c(40, 20, -500)))
  cp <- heatmap_tiles(toy_move_scores(), fill = "cp", order = "rank", clamp = 300)
  expect_equal(cp$value[1:3], c(40, 20, -300))           # clamped
})

test_that("order = 'percentile' gives tied moves the same height", {
  ms <- toy_move_scores()
  ms$score[1:3] <- c(30, 30, 10)
  t <- heatmap_tiles(ms, fill = "loss", order = "percentile", clamp = 300)
  expect_equal(t$ymax[1], t$ymax[2])
})

test_that("plot_move_heatmap() builds for every fill, side and order", {
  skip_if_not_installed("ggplot2")
  ms <- toy_move_scores()
  for (fill in c("loss", "loss_q", "win", "cp")) {
    for (side in c("both", "w", "b")) {
      p <- plot_move_heatmap(ms, fill = fill, side = side)
      expect_s3_class(p, "ggplot")
      expect_no_error(ggplot2::ggplot_build(p))
    }
  }
  p <- plot_move_heatmap(
    ms,
    order       = "percentile",
    neg_colour  = NULL,
    move_labels = FALSE,
    caption     = FALSE,
    title       = FALSE
  )
  expect_no_error(ggplot2::ggplot_build(p))
  expect_null(p$labels$title)
  # Draws to a device without error (exercises the custom geoms and keys)
  f <- withr::local_tempfile(fileext = ".png")
  grDevices::png(f, width = 800, height = 500)
  expect_no_error(print(plot_move_heatmap(ms)))
  grDevices::dev.off()
  expect_gt(file.size(f), 0)
})

test_that("plot_move_heatmap() checks its input", {
  skip_if_not_installed("ggplot2")
  expect_error(plot_move_heatmap(data.frame()), class = "stockfishR_bad_argument")
  expect_error(plot_move_heatmap(toy_move_scores()[0, ]), class = "stockfishR_bad_argument")
  expect_error(plot_move_heatmap(toy_move_scores(), fill = "nope"), "should be one of")
})

test_that("titles, strips and caption come from the PGN tags", {
  h  <- c(
    Event = "Rated blitz game", UTCDate = "2024.01.02", UTCTime = "03:04:05",
    White = "Ann", Black = "Bob", WhiteElo = "1500", BlackElo = "1600",
    WhiteRatingDiff = "+6", ECO = "B01", Opening = "Scandinavian",
    Site = "https://lichess.org/AbCd1234"
  )
  ms <- toy_move_scores(h)
  # title_sep is the middle-dot divider (compared by variable, so the test
  # doesn't depend on the session's locale)
  expect_identical(game_title(ms, tz = "UTC"), paste0("Rated blitz", title_sep, "2024-01-02 03:04 UTC"))
  expect_identical(game_id(ms), "AbCd1234")
  expect_identical(
    unname(strip_labels(ms)),
    paste0(c("White to move", "Black to move"), title_sep, c("Ann", "Bob"))
  )
  expect_identical(unname(strip_labels(ms, names = FALSE)), c("White to move", "Black to move"))
  expect_identical(player_part(ms, "White", md = FALSE), "White: Ann (1500) +6")
  expect_identical(player_part(ms, "Black", md = FALSE), "Black: Bob (1600) ?")
  expect_match(player_part(ms, "White", md = TRUE), "color:#41ab5d")
  expect_identical(
    strsplit(engine_caption(ms), title_sep, fixed = TRUE)[[1]],
    c("Stockfish 99", "Every legal move scored", "Evaluation depth = 5", "Median 6K nodes per position")
  )

  # Missing tags are left out
  bare <- toy_move_scores(character())
  expect_null(game_title(bare))
  expect_null(game_id(bare))
  expect_null(game_subtitle(bare))
  expect_null(player_part(bare, "White", md = FALSE))
})

test_that("a Site that is a place is not a game id", {
  expect_null(game_id(toy_move_scores(c(Site = "Paris FRA"))))
  expect_identical(game_id(toy_move_scores(c(GameId = "xyz", Site = "https://a/b"))), "xyz")
  expect_identical(pgn_tag(toy_move_scores(c(Date = "????.??.??")), "Date"), NA_character_)
})

test_that("md_escape() escapes markdown punctuation", {
  expect_identical(md_escape("_a*b_"), "\\_a\\*b\\_")
})

test_that("plot_filename() builds sortable names from tags", {
  tags <- c(UTCDate = "2024.01.02", UTCTime = "03:04:05", Site = "https://lichess.org/AbCd1234")
  expect_identical(plot_filename(tags), file.path(".", "heatmap202401020304AbCd1234.png"))
  expect_identical(
    plot_filename(tags, dir = "out", prefix = "g_", sep = "_", ext = "pdf"),
    file.path("out", "g_202401020304_AbCd1234.pdf")
  )
  expect_identical(plot_filename(c(Date = "1858.11.02")), file.path(".", "heatmap185811020000.png"))
  expect_identical(plot_filename(toy_move_scores(c(GameId = "a/b?c"))), file.path(".", "heatmapabc.png"))
  expect_match(plot_filename(c(White = "x")), "^\\./heatmap[0-9]{14}\\.png$")
})

test_that("plotting without ggplot2 is a clear error", {
  local_mocked_bindings(has_package = function(pkg) FALSE)
  expect_error(need_ggplot2(), class = "stockfishR_missing_package")
})
