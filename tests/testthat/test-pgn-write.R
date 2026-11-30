# Writing PGN.

test_that("as_pgn() writes the Seven Tag Roster first, in order", {
  pgn   <- as_pgn(c("e4", "e5"), tags = c(Opening = "King's Pawn", White = "A", Event = "Test"))
  lines <- strsplit(pgn, "\n")[[1]]
  tags  <- sub("^\\[(\\w+) .*$", "\\1", grep("^\\[", lines, value = TRUE))
  expect_identical(tags, c("Event", "Site", "Date", "Round", "White", "Black", "Result", "Opening"))
  expect_true('[Event "Test"]' %in% lines)
  expect_true('[Black "?"]' %in% lines)
  expect_true('[Date "????.??.??"]' %in% lines)
  expect_true('[Result "*"]' %in% lines)
  expect_identical(lines[length(lines)], "1. e4 e5 *")
  expect_match(pgn, "\n$")
})

test_that("the result argument wins over a Result tag, and is checked", {
  pgn <- as_pgn("e4", tags = c(Result = "0-1"), result = "1-0")
  expect_match(pgn, '[Result "1-0"]', fixed = TRUE)
  expect_match(pgn, "1. e4 1-0", fixed = TRUE)
  expect_error(as_pgn("e4", result = "2-0"), "should be one of")
  expect_error(as_pgn("e4", tags = c("x")), class = "stockfishR_bad_argument")
})

test_that("tag values are escaped", {
  pgn <- as_pgn("e4", tags = c(White = 'The "Kid" \\ X'))
  expect_match(pgn, '[White "The \\"Kid\\" \\\\ X"]', fixed = TRUE)
})

test_that("a FEN start adds SetUp/FEN and numbers moves from it", {
  fen <- "6k1/5ppp/8/8/8/8/r4PPP/6K1 b - - 0 20"
  pgn <- as_pgn(c("Ra1#"), result = "0-1", fen = fen)
  expect_match(pgn, '[SetUp "1"]', fixed = TRUE)
  expect_match(pgn, paste0('[FEN "', fen, '"]'), fixed = TRUE)
  expect_match(pgn, "20... Ra1# 0-1", fixed = TRUE)
  expect_identical(pgn_movetext(c("Kf1", "Kf8", "Ke1"), "*", fen = "8/8/8/8/8/8/8/K1k5 w - - 0 7"), "7. Kf1 Kf8 8. Ke1 *")
})

test_that("movetext wraps at 80 characters without orphaning move numbers", {
  san  <- rep(c("Nf3", "Nf6", "Ng1", "Ng8"), 15)
  text <- pgn_movetext(san, "1/2-1/2")
  lines <- strsplit(text, "\n")[[1]]
  expect_gt(length(lines), 1)
  expect_true(all(nchar(lines) <= 80))
  expect_false(any(grepl("[0-9]\\.$", lines)))
  expect_match(text, "1/2-1/2$")
})

test_that("write_pgn() writes and appends games", {
  f <- withr::local_tempfile(fileext = ".pgn")
  g1 <- as_pgn(c("e4", "e5"), tags = c(Event = "One"), result = "1-0")
  g2 <- as_pgn("d4", tags = c(Event = "Two"))
  expect_identical(write_pgn(list(g1, g2), f), f)
  text <- readLines(f)
  expect_identical(sum(grepl("^\\[Event", text)), 2L)
  write_pgn(g1, f, append = TRUE)
  expect_identical(sum(grepl("^\\[Event", readLines(f))), 3L)
  expect_error(write_pgn(list(1), f), class = "stockfishR_bad_argument")
})

test_that("a written game reads back to the same moves", {
  sf  <- local_engine()
  san <- c("e4", "e5", "Nf3", "Nc6", "Bb5", "a6", "Bxc6", "dxc6", "O-O")
  f   <- withr::local_tempfile(fileext = ".pgn")
  write_pgn(as_pgn(san, tags = c(White = "A", Black = "B")), f)
  g <- read_pgn_moves(f, engine = sf)
  expect_identical(g$san, san)
  expect_identical(g$headers[["White"]], "A")

  # From a FEN, too
  fen <- "6k1/5ppp/8/8/8/8/r4PPP/6K1 b - - 0 20"
  g2  <- read_pgn_moves(as_pgn("Ra1#", result = "0-1", fen = fen), engine = sf)
  expect_identical(g2$uci, "a2a1")
  expect_identical(g2$fen, fen)
})
