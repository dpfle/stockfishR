# Parsing engine output. Pure text, no engine needed.

test_that("a full info line is parsed into typed columns", {
  line <- paste(
    "info depth 18 seldepth 24 multipv 2 score cp -35 wdl 30 900 70",
    "nodes 3000000000 nps 1200000 hashfull 412 tbhits 0 time 2500",
    "pv e7e5 g1f3 b8c6"
  )
  r <- parse_info(line)
  expect_equal(nrow(r), 1)
  expect_identical(r$depth, 18L)
  expect_identical(r$seldepth, 24L)
  expect_identical(r$multipv, 2L)
  expect_identical(r$score_type, "cp")
  expect_identical(r$score, -35)
  expect_true(is.na(r$bound))
  expect_equal(c(r$win, r$draw, r$loss), c(0.03, 0.9, 0.07))
  expect_identical(r$nodes, 3e9)   # bigger than .Machine$integer.max
  expect_identical(r$time_ms, 2500)
  expect_identical(r$pv, "e7e5 g1f3 b8c6")
})

test_that("mate scores and bounds are recognised", {
  r <- parse_info(c(
    "info depth 5 score mate -3 nodes 100 pv a1a2",
    "info depth 6 score cp 20 upperbound nodes 200 pv a1a2",
    "info depth 7 score cp 25 lowerbound nodes 300 pv a1a2"
  ))
  expect_identical(r$score_type, c("mate", "cp", "cp"))
  expect_identical(r$score, c(-3, 20, 25))
  expect_identical(r$bound, c(NA, "upper", "lower"))
  expect_identical(r$multipv, c(1L, 1L, 1L))   # default when absent
})

test_that("lines without a score are dropped", {
  r <- parse_info(c(
    "info string NNUE evaluation using nn-xxxx.nnue",
    "info depth 10 currmove e2e4 currmovenumber 1",
    "bestmove e2e4"
  ))
  expect_equal(nrow(r), 0)
  expect_named(r, names(info_template()))
})

test_that("option lines are parsed, including names with spaces and combos", {
  o <- parse_options(c(
    "option name Threads type spin default 1 min 1 max 1024",
    "option name Clear Hash type button",
    "option name Ponder type check default false",
    "option name Debug Log File type string default ",
    "option name Style type combo default Normal var Solid var Normal var Risky"
  ))
  expect_identical(o$name, c("Threads", "Clear Hash", "Ponder", "Debug Log File", "Style"))
  expect_identical(o$type, c("spin", "button", "check", "string", "combo"))
  expect_identical(o$default[c(1, 3, 5)], c("1", "false", "Normal"))
  expect_identical(o$min[1], 1)
  expect_identical(o$max[1], 1024)
  expect_identical(o$vars[5], "Solid|Normal|Risky")
})

test_that("R values are formatted the way UCI expects", {
  expect_identical(uci_value(TRUE), "true")
  expect_identical(uci_value(1e6), "1000000")
  expect_identical(uci_value(64L), "64")
  expect_identical(uci_value("Normal"), "Normal")
  expect_error(uci_value(1:2), class = "stockfishR_bad_argument")
})

test_that("final_lines keeps the last line per multipv, in rank order", {
  info <- parse_info(c(
    "info depth 1 multipv 1 score cp 10 pv e2e4",
    "info depth 1 multipv 2 score cp 5 pv d2d4",
    "info depth 2 multipv 1 score cp 12 pv d2d4",
    "info depth 2 multipv 2 score cp 11 pv e2e4"
  ))
  f <- final_lines(info)
  expect_identical(f$depth, c(2L, 2L))
  expect_identical(f$pv, c("d2d4", "e2e4"))
})

test_that("FEN helpers count plies like Stockfish does", {
  expect_identical(fen_ply("rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1"), 0L)
  expect_identical(fen_ply("8/8/8/8/8/8/8/8 b - - 0 1"), 1L)
  expect_identical(fen_ply("8/8/8/8/8/8/8/8 w - - 3 12"), 22L)
  expect_identical(fen_ply("8/8/8/8/8/8/8/8 b - -"), 1L)   # fullmove missing
  expect_identical(fen_field("a b c", 2L), "b")
  expect_true(is.na(fen_field("a b c", 6L)))
})

test_that("print_pv_table() wraps long lines within the pv column", {
  withr::local_options(width = 40)
  pv  <- paste(rep(c("e2e4", "e7e5", "g1f3", "b8c6"), 6), collapse = " ")
  out <- utils::capture.output(print_pv_table(c(1L, 2L), c(pv, NA)))
  expect_identical(out[1], "multipv  pv")
  expect_true(all(nchar(out) <= 40))
  expect_gt(length(out), 3)                       # the long line wrapped
  expect_match(out[3], "^         \\S")           # continuation is indented
  expect_identical(out[length(out)], "      2  ")  # a missing pv is blank
})
