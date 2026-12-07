# Progress bars: the pure helpers, and a search with the bar forced on.

test_that("progress_fraction() follows the limit closest to done", {
  p <- progress_fraction(list(depth = 20), depth = 5, nodes = NA, elapsed_ms = 0)
  expect_equal(p$fraction, 0.25)
  expect_equal(p$unit, "depth")
  expect_equal(p$label, "depth 5/20")

  p <- progress_fraction(list(nodes = 2e6), depth = 12, nodes = 5e5, elapsed_ms = 0)
  expect_equal(p$fraction, 0.25)
  expect_equal(p$label, "nodes 500K/2.0M")

  p <- progress_fraction(list(movetime = 10000), depth = NA, nodes = NA, elapsed_ms = 2500)
  expect_equal(p$fraction, 0.25)
  expect_equal(p$label, "time 2.5s/10s")

  # Two limits: the time limit is further along, so it's the one shown
  p <- progress_fraction(
    list(depth = 30, movetime = 4000),
    depth      = 10,
    nodes      = NA,
    elapsed_ms = 3000
  )
  expect_equal(p$unit, "movetime")
  expect_equal(p$fraction, 0.75)

  # Never past full, and zero before the first info line
  expect_equal(progress_fraction(list(movetime = 100), NA, NA, 500)$fraction, 1)
  expect_equal(progress_fraction(list(depth = 10), NA, NA, 0)$label, "depth 0/10")
})

test_that("mate-only searches have no fraction", {
  p <- progress_fraction(list(mate = 3), depth = 4, nodes = 100, elapsed_ms = 10)
  expect_true(is.na(p$fraction))
  expect_equal(p$label, "Searching for mate in 3")
})

test_that("labels format counts, times and evaluations", {
  expect_equal(format_count(950), "950")
  expect_equal(format_count(12345), "12K")
  expect_equal(format_count(1.25e6), "1.2M")
  expect_equal(format_count(3.4e9), "3.4G")

  expect_equal(format_secs(500), "0.5s")
  expect_equal(format_secs(3000), "3s")
  expect_equal(format_secs(12000), "12s")
  expect_equal(format_secs(125000), "2m05s")

  cp   <- list(score_type = "cp", score = 35)
  mate <- list(score_type = "mate", score = 3)
  expect_equal(format_live_eval(cp, "w"), "+0.35")
  expect_equal(format_live_eval(cp, "b"), "-0.35")   # White's point of view
  expect_equal(format_live_eval(mate, "w"), "#3")
  expect_equal(format_live_eval(mate, "b"), "#-3")
})

test_that("latest_info() picks the last scored line of the best line", {
  lines <- c(
    "info depth 10 seldepth 14 multipv 1 score cp 30 nodes 1000 pv e2e4 e7e5",
    "info depth 10 seldepth 14 multipv 2 score cp 10 nodes 1200 pv d2d4",
    "info depth 11 currmove g1f3 currmovenumber 2"
  )
  li <- latest_info(lines)
  expect_equal(li$depth, 10L)
  expect_equal(li$score, 30)
  expect_equal(li$pv, "e2e4 e7e5")

  expect_equal(latest_info("info nodes 5000 nps 100000")$nodes, 5000)
  expect_null(latest_info(c("info string NNUE enabled", "readyok")))
})

test_that("progress is a display setting, not a search limit", {
  expect_false("progress" %in% search_limit_names())
})

test_that("show_progress() needs an interactive session and no batch", {
  local_mocked_bindings(is_interactive = function() FALSE)
  expect_false(show_progress(TRUE))

  local_mocked_bindings(is_interactive = function() TRUE)
  expect_true(show_progress(TRUE))
  expect_false(show_progress(FALSE))

  old <- the$batch_progress
  the$batch_progress <- TRUE
  withr::defer(the$batch_progress <- old)
  expect_false(show_progress(TRUE))
})

test_that("the search bar survives reaching its limit before bestmove", {
  # A movetime search often passes its time before `bestmove` arrives, and
  # cli closes a bar that reaches its total unless told not to, so the
  # updates after that failed with "Cannot find progress bar"
  fen  <- "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1"
  run  <- function() {
    tick <- search_progress(list(movetime = 1), fen, character())
    Sys.sleep(0.01)
    tick()
    tick()
    tick("info depth 5 seldepth 6 multipv 1 score cp 30 nodes 900 pv e2e4")
    TRUE
  }
  expect_true(run())
})

test_that("a search with the bar shown gives the same kind of result", {
  sf <- local_engine()
  local_mocked_bindings(is_interactive = function() TRUE)
  withr::local_options(cli.progress_show_after = 0, cli.dynamic = FALSE)

  # A mate search ends only when it finds one, so it gets a position with a
  # mate in one (Black's Qh4# after 1. f3 e5 2. g4)
  cases <- list(
    list(moves = c("e4", "e5"), depth = 8),
    list(moves = c("e4", "e5"), nodes = 20000),
    list(moves = c("e4", "e5"), movetime = 300),
    list(moves = c("f3", "e5", "g4"), mate = 1)
  )
  for (args in cases) {
    out <- utils::capture.output(
      res <- do.call(sf$analyse, args),
      type = "message"
    )
    expect_s3_class(res, "sf_search")
    expect_true(nzchar(res$bestmove))
  }

  # progress = FALSE draws nothing
  out <- utils::capture.output(
    invisible(sf$analyse(moves = "e4", movetime = 300, progress = FALSE)),
    type = "message"
  )
  expect_length(out, 0)
})

test_that("a batch hides the bars of the searches inside it", {
  sf <- local_engine()
  local_mocked_bindings(is_interactive = function() TRUE)
  withr::local_options(cli.progress_show_after = 0, cli.dynamic = FALSE)

  rv <- analyse_game(c("e4", "e5", "Nf3"), depth = 4, progress = FALSE, engine = sf)
  expect_s3_class(rv, "sf_review")
  expect_false(isTRUE(the$batch_progress))   # restored on return
})
