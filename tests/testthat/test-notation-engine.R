# SAN <-> UCI conversion with the engine as move generator.

test_that("a whole game converts SAN -> UCI -> SAN losslessly", {
  sf  <- local_engine()
  pgn <- read_pgn_moves(opera_game_pgn, engine = sf)
  expect_identical(pgn$uci, opera_game_uci)
  expect_identical(pgn$headers[["White"]], "Paul Morphy")
  expect_null(pgn$fen)

  san <- uci_to_san(opera_game_uci, engine = sf)
  expect_identical(san, pgn$san)
  expect_identical(san[c(21, 22, 23, 33)], c("Bxb5+", "Nbd7", "O-O-O", "Rd8#"))
})

test_that("conversion restores the engine's position", {
  sf <- local_engine()
  sf$position(moves = "e2e4")
  fen <- sf$fen
  san_to_uci("e5", moves = "e2e4", engine = sf)
  expect_identical(sf$fen, fen)
})

test_that("PGN can be read from a file", {
  sf   <- local_engine()
  path <- withr::local_tempfile(fileext = ".pgn")
  writeLines(opera_game_pgn, path)
  expect_identical(read_pgn_moves(path, engine = sf)$uci, opera_game_uci)
})

test_that("alternatives are converted from one position", {
  sf <- local_engine()
  expect_identical(
    uci_to_san(c("e2e4", "g1f3", "e2e5", NA), sequence = FALSE, engine = sf),
    c("e4", "Nf3", NA, NA)
  )
  expect_identical(
    san_to_uci(c("e4", "Nf3"), sequence = FALSE, engine = sf),
    c("e2e4", "g1f3")
  )
  expect_error(
    san_to_uci(c("e4", "Nf4"), sequence = FALSE, engine = sf),
    class = "stockfishR_illegal_move"
  )
})

test_that("an illegal SAN move in a sequence names the move", {
  sf  <- local_engine()
  err <- tryCatch(
    san_to_uci(c("e4", "e5", "Ke3"), engine = sf),
    stockfishR_illegal_move = function(e) e
  )
  expect_identical(err$index, 3L)
  expect_match(conditionMessage(err), "2. Ke3")
})

test_that("promotion, en passant and FEN starts work", {
  sf <- local_engine()
  promo_fen <- "8/4P3/8/8/8/8/8/k6K w - - 0 1"
  expect_identical(san_to_uci("e8=Q", fen = promo_fen, engine = sf), "e7e8q")
  expect_identical(uci_to_san("e7e8n", fen = promo_fen, engine = sf), "e8=N")

  ep_fen <- "4k3/8/8/3pP3/8/8/8/4K3 w - d6 0 1"
  expect_identical(uci_to_san("e5d6", fen = ep_fen, engine = sf), "exd6")
})
