# Function-style wrappers over the Stockfish methods.

ruy <- c("e2e4", "e7e5", "g1f3", "b8c6", "f1b5")

test_that("analyse() matches the method and sets the engine's position", {
  sf  <- local_engine()
  res <- analyse(moves = ruy, depth = 6, engine = sf)
  expect_s3_class(res, "sf_search")
  expect_identical(sf$stm, "b")
  expect_match(sf$fen, "^r1bqkbnr/pppp1ppp/2n5/1B2p3/4P3/5N2")
})

test_that("with no search limit the wrappers fall back to a short search", {
  sf <- local_engine()
  withr::defer(the$fallback_shown <- character())
  the$fallback_shown <- character()

  expect_message(res <- analyse(moves = ruy, engine = sf), class = "stockfishR_fallback")
  expect_s3_class(res, "sf_search")
  expect_message(best_move(moves = ruy, engine = sf), NA)          # shown once per session
  expect_message(analyse(moves = ruy, depth = 4, engine = sf), NA) # never with a limit

  # A default limit on the engine counts as given
  sf$set_defaults(depth = 4)
  the$fallback_shown <- character()
  expect_message(ev <- position_eval(moves = ruy, engine = sf), NA)
  expect_identical(ev$depth, 4L)
})

test_that("compare_moves() passes candidates through", {
  sf  <- local_engine()
  res <- compare_moves(c("a6", "Nf6"), moves = ruy, depth = 6, engine = sf)
  expect_setequal(intersect(res$final$san, c("a6", "Nf6")), c("a6", "Nf6"))
  expect_true(all(c("a7a6", "g8f6") %in% res$final$move[res$final$requested]))

  res2 <- compare_moves("a7a6", moves = ruy, include_best = FALSE, depth = 6, engine = sf)
  expect_identical(res2$final$move, "a7a6")

  # SAN and UCI mixed; `moves` is the position, not the candidates
  res3 <- compare_moves(c("a6", "g8f6"), moves = ruy, include_best = FALSE, depth = 6, engine = sf)
  expect_setequal(res3$final$move, c("a7a6", "g8f6"))
  expect_error(compare_moves(moves = ruy, engine = sf), "candidates")   # required
  local_quiet_fallbacks()   # no limit given before the error
  expect_error(compare_moves(character(), moves = ruy, engine = sf), class = "stockfishR_bad_argument")
})

test_that("best_move() returns UCI or SAN, and NA when the game is over", {
  sf <- local_engine()
  # Mate in one: Ra8#
  fen <- "6k1/5ppp/8/8/8/8/5PPP/R5K1 w - - 0 1"
  expect_identical(best_move(fen = fen, depth = 6, engine = sf), "Ra8#")   # SAN by default
  expect_identical(best_move(fen = fen, depth = 6, notation = "uci", engine = sf), "a1a8")
  expect_identical(best_move(fen = fen, moves = "a1a8", depth = 4, engine = sf), NA_character_)
  expect_error(best_move(depth = 2, notation = "fan", engine = sf), "should be one of")
})

test_that("position_eval() gives one row with both points of view", {
  sf <- local_engine()
  ev <- position_eval(moves = "e2e4", depth = 6, engine = sf)
  expect_s3_class(ev, "data.frame")
  expect_equal(nrow(ev), 1)
  expect_named(ev, c("stm", "score_type", "score", "score_white", "win", "draw", "loss", "depth", "bestmove", "fen"))
  expect_identical(ev$stm, "b")
  expect_equal(ev$score_white, -ev$score)

  # Already mate: score is mate 0
  mated <- position_eval(moves = c("f2f3", "e7e5", "g2g4", "d8h4"), depth = 3, engine = sf)
  expect_identical(mated$score_type, "mate")
  expect_identical(mated$bestmove, "(none)")
  if ("UCI_ShowWDL" %in% sf$options$name) {
    # No search at mate, so no engine WDL: filled in as the known result
    expect_identical(c(mated$win, mated$draw, mated$loss), c(0, 0, 1))
    stalemate <- position_eval(fen = "7k/5Q2/6K1/8/8/8/8/8 b - - 0 1", depth = 3, engine = sf)
    expect_identical(c(stalemate$win, stalemate$draw, stalemate$loss), c(0, 1, 0))
  }
})

test_that("position queries: legal_moves(), in_check(), fen_after(), side_to_move()", {
  sf <- local_engine()
  expect_length(legal_moves(engine = sf), 20)
  expect_true("Nf3" %in% legal_moves(notation = "san", engine = sf))
  expect_true("e7e5" %in% legal_moves(moves = "e2e4", engine = sf))

  fools <- c("f2f3", "e7e5", "g2g4", "d8h4")
  expect_true(in_check(moves = fools, engine = sf))
  expect_identical(legal_moves(moves = fools, engine = sf), character())
  expect_identical(legal_moves(moves = fools, notation = "san", engine = sf), character())
  expect_false(in_check(engine = sf))

  expect_identical(
    fen_after(c("e2e4", "c7c5"), engine = sf),
    "rnbqkbnr/pp1ppppp/8/2p5/4P3/8/PPPP1PPP/RNBQKBNR w KQkq - 0 2"
  )
  expect_identical(side_to_move(moves = "e2e4", engine = sf), "b")
  expect_error(fen_after(c("e2e4", "e2e4"), engine = sf), class = "stockfishR_error")
})

test_that("wrappers default to the shared engine", {
  skip_if_no_engine()
  withr::defer(sf_set_default(NULL))
  expect_length(legal_moves(), 20)
  expect_identical(side_to_move(moves = "e2e4"), "b")
})

test_that("analyse() is the same function as analyse_position()", {
  expect_identical(analyse, analyse_position)
  expect_identical(caller_name(quote(analyse(fen)), "x"), "analyse")
  expect_identical(caller_name(quote(stockfishR::analyse(fen)), "x"), "stockfishR::analyse")
  expect_identical(caller_name(quote(analyse_position()), "x"), "analyse_position")
  expect_identical(caller_name(as.call(list(function() 1)), "analyse_position"), "analyse_position")
})

test_that("moves can be SAN, UCI or a mix", {
  sf  <- local_engine()
  san <- c("e4", "e5", "Nf3", "Nc6", "Bb5")
  uci <- c("e2e4", "e7e5", "g1f3", "b8c6", "f1b5")
  expect_identical(as_uci_moves(san, engine = sf), uci)
  expect_identical(as_uci_moves(uci, engine = sf), uci)
  expect_identical(as_uci_moves(c("e2e4", "e5", "g1f3", "Nc6", "Bb5"), engine = sf), uci)
  expect_identical(as_uci_moves(character(), engine = sf), character())

  expect_identical(fen_after(san, engine = sf), fen_after(uci, engine = sf))
  sf$position(moves = san)
  expect_identical(sf$stm, "b")
  expect_identical(legal_moves(moves = c("f3", "e5", "g4", "Qh4#"), engine = sf), character())
  expect_error(fen_after(c("e4", "e4"), engine = sf), "illegal", class = "stockfishR_illegal_move")

  fen <- "6k1/5ppp/8/8/8/8/5PPP/R5K1 w - - 0 1"
  expect_identical(fen_after("Ra8#", fen = fen, engine = sf), fen_after("a1a8", fen = fen, engine = sf))
})

test_that("analyse_fen() and analyse_pgn() are the same functions", {
  expect_identical(analyse_fen, analyse_position)
  expect_identical(analyse_pgn, analyse_game)
})
