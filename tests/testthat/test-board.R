# Text diagrams: print_board(), as_board(), format(), print(), as.matrix().

test_that("the starting position needs no engine and reads correctly", {
  b <- as_board()
  expect_s3_class(b, "sf_board")
  m <- as.matrix(b)
  expect_identical(dim(m), c(8L, 8L))
  expect_identical(dimnames(m), list(as.character(8:1), letters[1:8]))
  expect_identical(unname(m["1", ]), c("R", "N", "B", "Q", "K", "B", "N", "R"))
  expect_identical(unname(m["7", ]), rep("p", 8))
  expect_identical(m["4", "e"], "")
  expect_true(is.na(b$check))
})

test_that("format() draws ranks, files and the footer", {
  out <- format(as_board())
  expect_identical(out[1], "8  r n b q k b n r")
  expect_identical(out[8], "1  R N B Q K B N R")
  expect_identical(out[10], "   a b c d e f g h")
  expect_identical(out[12], "White to move (move 1).")
  expect_identical(out[13], "Castling: KQkq")
  expect_length(out, 13)
})

test_that("flip = TRUE draws the board from Black's side", {
  out <- format(as_board(), flip = TRUE)
  expect_identical(out[1], "1  R N B K Q B N R")
  expect_identical(out[8], "8  r n b k q b n r")
  expect_identical(out[10], "   h g f e d c b a")
})

test_that("unicode pieces, and the option that sets them", {
  skip_if_not(l10n_info()[["UTF-8"]], "Not a UTF-8 locale")
  out <- format(as_board(), pieces = "unicode")
  expect_identical(out[1], "8  \u265c \u265e \u265d \u265b \u265a \u265d \u265e \u265c")
  expect_identical(out[5], paste0("4  ", paste(rep("\u00b7", 8), collapse = " ")))
  withr::local_options(stockfishR.board_pieces = "unicode")
  expect_identical(format(as_board())[1], out[1])
  expect_error(format(as_board(), pieces = "emoji"), "should be one of")
})

test_that("the footer shows en passant and missing castling rights", {
  fen <- "rnbqkbnr/ppp1p1pp/8/3pPp2/8/8/PPPP1PPP/RNBQKBNR w - f6 0 3"
  out <- format(as_board(fen))
  expect_true("Castling: none" %in% out)
  expect_true("En passant: f6" %in% out)
  expect_identical(out[1], "8  r n b q k b n r")
  expect_identical(out[4], "5  . . . p P p . .")
})

test_that("a malformed FEN is an error", {
  expect_error(as_board("rnbqkbnr/pppppppp/8/8 w - - 0 1"), class = "stockfishR_bad_argument")
  expect_error(as_board("rnbqkbnr/ppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w - - 0 1"), class = "stockfishR_bad_argument")
  expect_error(as_board("rnbqkbnx/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w - - 0 1"), class = "stockfishR_bad_argument")
  expect_error(as_board(c("a", "b")), class = "stockfishR_bad_argument")
})

test_that("print() and print_board() print and return the board invisibly", {
  b <- as_board()
  expect_output(res <- withVisible(print(b)), "a b c d e f g h")
  expect_false(res$visible)
  expect_identical(res$value, b)

  expect_output(res <- withVisible(print_board(flip = TRUE)), "h g f e d c b a")
  expect_false(res$visible)
  expect_identical(res$value, b)
})

test_that("with moves, the engine plays them and reports the last move", {
  sf <- local_engine()
  b  <- as_board(moves = c("e2e4", "e7e5", "g1f3", "b8c6", "f1b5"), engine = sf)
  expect_identical(b$last_move, "f1b5")
  expect_identical(b$last_san, "Bb5")
  expect_false(b$check)
  out <- format(b)
  expect_identical(out[4], "5  . B . . p . . .")
  expect_identical(out[12], "Black to move (move 3). Last move: 3. Bb5")

  # Black's move: numbered "2..." with White to move
  b2 <- as_board(moves = c("e2e4", "e7e5", "g1f3", "b8c6"), engine = sf)
  expect_match(format(b2)[12], "White to move \\(move 3\\)\\. Last move: 2\\.\\.\\. Nc6$")

  mate <- as_board(moves = c("f2f3", "e7e5", "g2g4", "d8h4"), engine = sf)
  expect_true(mate$check)
  expect_match(format(mate)[12], "^White to move, in check .*Qh4#$")

  expect_error(as_board(moves = "e2e5", engine = sf), class = "stockfishR_illegal_move")
})
