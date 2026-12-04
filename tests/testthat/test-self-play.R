# Self-play: the draw-rule helpers (no engine), then players and games.

test_that("insufficient_material() recognises dead positions", {
  expect_true(insufficient_material("8/8/4k3/8/8/4K3/8/8 w - - 0 1"))          # K v K
  expect_true(insufficient_material("8/8/4k3/8/8/4K3/8/6N1 w - - 0 1"))        # K+N v K
  expect_true(insufficient_material("8/8/4k3/8/8/4K3/8/5B2 b - - 0 1"))        # K+B v K
  expect_true(insufficient_material("8/8/4k3/8/2b5/4K3/8/5B2 w - - 0 1"))      # bishops, same colour
  expect_false(insufficient_material("8/8/4k3/8/3b4/4K3/8/5B2 w - - 0 1"))     # opposite colours
  expect_false(insufficient_material("8/8/4k3/8/8/4K3/8/5NN1 w - - 0 1"))      # two knights
  expect_false(insufficient_material("8/8/4k3/8/8/4K3/7P/8 w - - 0 1"))        # a pawn
  expect_false(insufficient_material("8/8/4k3/8/8/4K3/8/7R w - - 0 1"))        # a rook
})

test_that("repetition_key() ignores the move counters", {
  expect_identical(
    repetition_key("8/8/4k3/8/8/4K3/8/8 w - - 12 40"),
    repetition_key("8/8/4k3/8/8/4K3/8/8 w - - 0 1")
  )
  expect_false(identical(
    repetition_key("8/8/4k3/8/8/4K3/8/8 w - - 0 1"),
    repetition_key("8/8/4k3/8/8/4K3/8/8 b - - 0 1")
  ))
})

test_that("game_status() applies mate, stalemate and the draw rules", {
  kk  <- "8/8/4k3/8/8/4K3/8/8 w - - 0 1"
  pos <- "8/8/4k3/8/8/4K3/7P/8 w - - 0 1"
  expect_identical(game_status(pos, character(), TRUE, character(), "w"), c("0-1", "checkmate"))
  expect_identical(game_status(pos, character(), TRUE, character(), "b"), c("1-0", "checkmate"))
  expect_identical(game_status(pos, character(), FALSE, character(), "w"), c("1/2-1/2", "stalemate"))
  expect_null(game_status(pos, character(), FALSE, "h2h3", "w"))

  key <- repetition_key(pos)
  expect_null(game_status(pos, key, FALSE, "h2h3", "w"))                       # twice
  expect_identical(game_status(pos, c(key, key), FALSE, "h2h3", "w"), c("1/2-1/2", "threefold"))

  fifty <- "8/8/4k3/8/8/4K3/7P/8 w - - 100 80"
  expect_identical(game_status(fifty, character(), FALSE, "h2h3", "w"), c("1/2-1/2", "fifty_move"))
  expect_identical(game_status(kk, character(), FALSE, "e3e4", "w"), c("1/2-1/2", "insufficient_material"))
  # Draw rules wait until a move has been played; mate doesn't
  expect_null(game_status(kk, character(), FALSE, "e3e4", "w", moved = FALSE))
  expect_identical(game_status(pos, character(), TRUE, character(), "w", moved = FALSE), c("0-1", "checkmate"))
})

test_that("played_move_scores() falls back to the deepest line for the move", {
  info <- data.frame(
    depth = c(1L, 2L, 3L), score_type = c("cp", "cp", "mate"), score_white = c(10, 20, 2),
    nodes = c(1, 2, 3), time_ms = c(1, 2, 3), pv = c("a2a3 a7a6", "a2a3 h7h6", "e2e4 e7e5"),
    stringsAsFactors = FALSE
  )
  res <- list(final = data.frame(move = "e2e4", info[3, ], stringsAsFactors = FALSE), info = info)
  expect_identical(played_move_scores(res, "e2e4")$mate_white, 2)
  expect_identical(played_move_scores(res, "e2e4")$score_white, NA_real_)
  a3 <- played_move_scores(res, "a2a3")
  expect_identical(a3$score_white, 20)
  expect_identical(a3$depth, 2L)
  expect_null(played_move_scores(res, "h2h4"))
})

test_that("sf_player() validates its settings", {
  path <- skip_if_no_engine()
  expect_error(sf_player(elo = 1500, skill = 3, path = path), class = "stockfishR_bad_argument")
  expect_error(sf_player(skill = 21, path = path), class = "stockfishR_bad_argument")
  expect_error(sf_player(limits = list(), path = path), class = "stockfishR_bad_argument")
  expect_error(sf_player(limits = list(5), path = path), class = "stockfishR_bad_argument")
  # Checked up front, not at the first move of a game
  expect_error(sf_player(limits = list(foo = 1), path = path), "foo", class = "stockfishR_bad_argument")
  expect_error(sf_player(limits = list(multipv = 3), path = path), class = "stockfishR_bad_argument")
  expect_error(sf_player(limits = list(timeout = 5), path = path), class = "stockfishR_bad_argument")
  expect_error(sf_player(limits = list(depth = 0), path = path), class = "stockfishR_bad_argument")
  expect_error(sf_player(limits = list(nodes = NA), path = path), class = "stockfishR_bad_argument")
  expect_error(sf_player(elo = 100, path = path), "between")

  p <- sf_player(elo = 1500, limits = list(depth = 3), path = path)
  withr::defer(p$engine$quit())
  expect_s3_class(p, "sf_player")
  expect_match(p$name, "\\(Elo 1500\\)$")
  expect_true(p$engine$get_option("UCI_LimitStrength"))
  expect_identical(p$engine$get_option("UCI_Elo"), 1500)
  expect_identical(p$engine$get_option("MultiPV"), 4)
  expect_output(print(p), "limits: depth = 3")
})

test_that("self_play() plays a fixed opening into mate and records it", {
  path <- skip_if_no_engine()
  p <- sf_player(limits = list(depth = 4), name = "SF", path = path)
  withr::defer(p$engine$quit())

  # Fool's mate as the opening: the game is over before the engine moves
  g <- self_play(p, p, opening = c("f2f3", "e7e5", "g2g4", "d8h4"))
  expect_s3_class(g, "sf_game")
  expect_identical(g$result, "0-1")
  expect_identical(g$winner, "black")
  expect_identical(g$termination, "checkmate")
  expect_identical(g$plies, 4L)
  expect_identical(g$moves$san, c("f3", "e5", "g4", "Qh4#"))
  expect_identical(g$moves$source, rep("opening", 4))
  expect_identical(g$moves$move_no, c(1L, 1L, 2L, 2L))
  expect_match(g$pgn, "1. f3 e5 2. g4 Qh4# 0-1", fixed = TRUE)
  expect_match(g$pgn, '[White "SF"]', fixed = TRUE)
  expect_output(print(g), "checkmate")

  expect_error(self_play(p, p, opening = "e2e5"), class = "stockfishR_illegal_move")
  expect_error(self_play(p, "x"), class = "stockfishR_bad_argument")
})

test_that("self_play() finds a mate from a FEN and stops at max_plies", {
  path <- skip_if_no_engine()
  p <- sf_player(limits = list(depth = 6), path = path)
  withr::defer(p$engine$quit())

  fen <- "6k1/5ppp/8/8/8/8/5PPP/R5K1 w - - 0 1"
  g   <- self_play(p, p, fen = fen)
  expect_identical(g$result, "1-0")
  expect_identical(g$moves$san, "Ra8#")
  expect_identical(g$moves$source, "engine")
  expect_identical(g$moves$mate_white, 1)
  expect_match(g$pgn, '[FEN "6k1/5ppp', fixed = TRUE)
  expect_identical(g$fen_start, fen)

  set.seed(1)
  g2 <- self_play(p, p, random_plies = 3, max_plies = 5)
  expect_identical(g2$result, "*")
  expect_identical(g2$termination, "max_plies")
  expect_identical(g2$plies, 5L)
  expect_identical(g2$moves$source, c(rep("random", 3), "engine", "engine"))
  expect_true(all(is.na(g2$moves$score_white[1:3])))
  expect_false(anyNA(g2$moves$depth[4:5]))

  # The same seed gives the same random moves
  set.seed(1)
  expect_identical(self_play(p, p, random_plies = 3, max_plies = 3)$moves$uci, g2$moves$uci[1:3])
})

test_that("self_play() detects a draw by insufficient material and adds check marks", {
  path <- skip_if_no_engine()
  p <- sf_player(limits = list(depth = 4), path = path)
  withr::defer(p$engine$quit())
  # White captures the last black piece: K+B v K
  g <- self_play(p, p, fen = "8/8/4k3/8/8/2B5/8/r3K3 w - - 0 1", opening = "c3a1")
  expect_identical(g$termination, "insufficient_material")
  expect_identical(g$result, "1/2-1/2")
  expect_identical(g$moves$san, "Bxa1")

  g2 <- self_play(p, p, fen = "4k3/8/8/8/8/8/8/R3K3 w - - 0 1", opening = c("a1a8"))
  expect_identical(g2$moves$san[1], "Ra8+")
})

test_that("games from different players write to a PGN file", {
  path <- skip_if_no_engine()
  w <- sf_player(skill = 0, limits = list(depth = 1), path = path)
  b <- sf_player(limits = list(depth = 2), path = path)
  withr::defer({ w$engine$quit(); b$engine$quit() })
  g <- self_play(w, b, max_plies = 6)
  expect_identical(g$white$name, w$name)
  expect_identical(g$black$limits, list(depth = 2))
  f <- withr::local_tempfile(fileext = ".pgn")
  write_pgn(list(g, g), f)
  expect_identical(sum(grepl("^\\[Event", readLines(f))), 2L)
})

test_that("the opening can be SAN, UCI or both", {
  path <- skip_if_no_engine()
  p    <- sf_player(limits = list(depth = 1), name = "SF", path = path)
  withr::defer(p$engine$quit())
  g    <- self_play(p, p, opening = c("f3", "e7e5", "g4", "Qh4#"))
  expect_identical(g$moves$uci[1:4], c("f2f3", "e7e5", "g2g4", "d8h4"))
  expect_identical(g$termination, "checkmate")
})

test_that("self_play() from a finished position plays no moves", {
  path   <- skip_if_no_engine()
  player <- sf_player(limits = list(depth = 2), path = path)
  withr::defer(player$engine$quit())
  # Fool's mate: White is already mated
  mated <- "rnb1kbnr/pppp1ppp/8/4p3/6Pq/5P2/PPPPP2P/RNBQKBNR w KQkq - 1 3"
  game  <- self_play(player, player, fen = mated)
  expect_identical(game$result, "0-1")
  expect_identical(game$termination, "checkmate")
  expect_identical(game$plies, 0L)
  expect_equal(nrow(game$moves), 0)
  expect_identical(game$fen_final, mated)
  expect_match(game$pgn, "\n0-1\n$")
})
