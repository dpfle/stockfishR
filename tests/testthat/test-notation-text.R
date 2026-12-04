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

test_that("; and {} comments are read left to right, whichever comes first", {
  # A ";" inside braces doesn't end the line, and a "{" in a ";" comment
  # doesn't open a brace comment
  expect_identical(parse_movetext("1. e4 {a; b} e5 2. Nf3 *"), c("e4", "e5", "Nf3"))
  expect_identical(
    parse_movetext("1. e4 ; see {here\n1... e5 2. Nf3 {x} Nc6 *"),
    c("e4", "e5", "Nf3", "Nc6")
  )
  # Brace comments can span lines
  lines <- c("1. e4 {a long", "comment; still} e5 *")
  expect_identical(parse_movetext(split_first_game(lines)$movetext), c("e4", "e5"))
})

test_that("% escape lines are ignored", {
  lines <- c("% exported by a tool", '[White "A"]', "", "1. e4 e5", "%comment 2. d4", "2. Nf3 *")
  g <- split_first_game(lines)
  expect_identical(parse_tags(g$tags), c(White = "A"))
  expect_identical(parse_movetext(g$movetext), c("e4", "e5", "Nf3"))
})

test_that("escaped quotes and backslashes in tag values are unescaped", {
  tags <- c('[Event "The \\"Immortal\\" game"]', '[Site "a\\\\b"]')
  expect_identical(parse_tags(tags), c(Event = 'The "Immortal" game', Site = "a\\b"))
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

test_that("san_core uses the full square when neither file nor rank is unique", {
  # Queens on a1, a3 and c1 can all reach b2: a3 shares the file, c1 the rank
  b     <- fen_board("4k3/8/8/8/8/Q7/8/Q1Q1K3 w - - 0 1")
  legal <- c("a1b2", "a3b2", "c1b2", "e1e2")
  expect_identical(san_core("a1b2", legal, b), "Qa1b2")
  expect_identical(san_core("a3b2", legal, b), "Q3b2")   # file a is shared, rank 3 isn't
  expect_identical(san_core("c1b2", legal, b), "Qcb2")   # file c is unique
})

test_that("match_san rejects what isn't a move", {
  b <- fen_board(start_fen)
  expect_identical(match_san("", "e2e4", b, "w"), character())
  expect_identical(match_san("hello", "e2e4", b, "w"), character())
})
