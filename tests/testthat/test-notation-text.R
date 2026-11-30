# PGN text handling and SAN matching. Pure functions, no engine needed.

start_fen <- "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1"

test_that("movetext is reduced to SAN tokens", {
  txt <- paste(
    "1. e4 {best by test} e5 2. Nf3!? (2. f4 exf4 (2... d5)) Nc6 $1",
    "3. Bb5 a6?! 4... Nf6 5. exd6 e.p. 1-0"
  )
  expect_identical(
    parse_movetext(txt),
    c("e4", "e5", "Nf3", "Nc6", "Bb5", "a6", "Nf6", "exd6")
  )
})

test_that("only the first game of a multi-game PGN is used", {
  lines <- c(
    '[White "A"]', '[Black "B"]', "", "1. e4 e5 ; a comment", "2. Nf3 1-0", "",
    '[White "C"]', "", "1. d4 d5 0-1"
  )
  g <- split_first_game(lines)
  expect_identical(parse_tags(g$tags), c(White = "A", Black = "B"))
  expect_identical(parse_movetext(g$movetext), c("e4", "e5", "Nf3"))
})

test_that("fen_board maps squares to pieces", {
  b <- fen_board(start_fen)
  expect_length(b, 64)
  expect_identical(unname(b[c("e1", "e8", "a2", "h7", "e4")]), c("K", "k", "P", "p", ""))
})

test_that("match_san handles pieces, pawns, castling and promotion", {
  b <- fen_board(start_fen)
  legal <- c("e2e4", "e2e3", "g1f3", "g1h3", "b1c3")
  expect_identical(match_san("e4", legal, b, "w"), "e2e4")
  expect_identical(match_san("Nf3+", legal, b, "w"), "g1f3")
  expect_identical(match_san("Nf4", legal, b, "w"), character())

  # Two knights that can both reach d2: ambiguous without disambiguation
  b2 <- fen_board("4k3/8/8/8/8/8/8/1N2KN2 w - - 0 1")
  legal2 <- c("b1d2", "f1d2", "e1e2")
  expect_length(match_san("Nd2", legal2, b2, "w"), 2)
  expect_identical(match_san("Nbd2", legal2, b2, "w"), "b1d2")

  # Castling with letter O or digit 0
  b3 <- fen_board("r3k2r/8/8/8/8/8/8/R3K2R w KQkq - 0 1")
  legal3 <- c("e1g1", "e1c1", "e1f1")
  expect_identical(match_san("O-O", legal3, b3, "w"), "e1g1")
  expect_identical(match_san("0-0-0", legal3, b3, "w"), "e1c1")

  # Promotion, with or without "="
  b4 <- fen_board("8/4P3/8/8/8/8/8/k6K w - - 0 1")
  legal4 <- c("e7e8q", "e7e8r", "e7e8b", "e7e8n")
  expect_identical(match_san("e8=Q", legal4, b4, "w"), "e7e8q")
  expect_identical(match_san("e8N", legal4, b4, "w"), "e7e8n")
})

test_that("san_core disambiguates by file, then rank, then square", {
  b <- fen_board("4k3/8/8/8/8/8/8/1N2KN2 w - - 0 1")
  expect_identical(san_core("b1d2", c("b1d2", "f1d2"), b), "Nbd2")

  # Rooks on a1 and a5 both reach a3: same file, so use the rank
  b2 <- fen_board("4k3/8/8/R7/8/8/8/R3K3 w - - 0 1")
  expect_identical(san_core("a1a3", c("a1a3", "a5a3"), b2), "R1a3")

  # En passant: a pawn changing file onto an empty square is a capture
  b3 <- fen_board("4k3/8/8/3pP3/8/8/8/4K3 w - d6 0 1")
  expect_identical(san_core("e5d6", "e5d6", b3), "exd6")
})

test_that("a failing engine argument gives one clean error, no extra warning", {
  # Stands in for sf_default() on a machine with no engine installed
  no_engine <- function() sf_abort("No engine.", class = "stockfishR_no_engine")
  expect_no_warning(
    expect_error(san_to_uci("e4", engine = no_engine()), class = "stockfishR_no_engine")
  )
  expect_no_warning(
    expect_error(uci_to_san("e2e4", engine = no_engine()), class = "stockfishR_no_engine")
  )
})
