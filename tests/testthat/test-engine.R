# The Stockfish class against a real engine. Skipped when none is found.

test_that("the engine starts, identifies itself and lists options", {
  sf <- local_engine()
  expect_true(sf$is_alive())
  expect_match(sf$id, "Stockfish")
  expect_true(all(c("Threads", "Hash", "MultiPV") %in% sf$options$name))
  expect_identical(sf$stm, "w")
  expect_match(sf$fen, "^rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w")
  expect_output(print(sf), "<Stockfish>")
})

test_that("fields are read-only", {
  sf <- local_engine()
  expect_error(sf$fen <- "x", class = "stockfishR_read_only")
  expect_error(sf$path <- "x", class = "stockfishR_read_only")
})

test_that("options are matched case-insensitively and remembered", {
  sf <- local_engine()
  expect_identical(sf$get_option("multipv"), 1)          # the default, as a number
  sf$set_option("multipv", 3)
  expect_identical(sf$get_option("MultiPV"), 3)
  expect_identical(sf$get_option("Threads"), 1)          # set by local_engine()
  expect_error(sf$set_option("NoSuchOption", 1), class = "stockfishR_unknown_option")
  expect_no_error(sf$set_option("Clear Hash"))           # a button, no value
})

test_that("Stockfish$new() takes flat settings, which become its defaults", {
  path <- skip_if_no_engine()
  sf   <- Stockfish$new(path, threads = 1, hash = 16, depth = 6, skill_level = 10, uci_showwdl = FALSE)
  withr::defer(sf$quit())
  expect_identical(sf$get_option("Skill Level"), 10)
  expect_identical(sf$get_option("UCI_ShowWDL"), FALSE)
  expect_identical(
    sf$defaults,
    list(depth = 6, skill_level = 10, uci_showwdl = FALSE)
  )
  expect_output(print(sf), "defaults: depth = 6, skill_level = 10, uci_showwdl = FALSE")
  expect_error(sf$defaults <- list(), class = "stockfishR_read_only")

  # A single unnamed list works too, e.g. the defaults of another engine
  sf2 <- Stockfish$new(path, sf$defaults)
  withr::defer(sf2$quit())
  expect_identical(sf2$defaults, sf$defaults)

  # `timeout` is the search timeout, a default like the others
  withr::local_options(stockfishR.startup_timeout = 10)
  sf3 <- Stockfish$new(path, timeout = 120)
  withr::defer(sf3$quit())
  expect_identical(sf3$defaults, list(timeout = 120))

  expect_error(Stockfish$new(path, depht = 6), "depht", class = "stockfishR_bad_argument")
  expect_error(Stockfish$new(list(depth = 6)), "give the path first", class = "stockfishR_bad_argument")
  expect_error(Stockfish$new(path, multipv = 0), "from 1 to")
})

test_that("$go() and $analyse() use the default limits unless given their own", {
  sf <- local_engine(depth = 5)
  res <- sf$go()
  expect_equal(max(res$info$depth), 5)
  res <- sf$analyse(moves = "e2e4", nodes = 2000)          # replaces the default bound
  expect_lt(max(res$info$nodes), 10000)
  expect_equal(max(sf$analyse(moves = "e2e4")$info$depth), 5)   # one-off

  sf$set_defaults(depth = NULL)
  expect_error(sf$go(), "set_defaults", class = "stockfishR_bad_argument")
})

test_that("$set_defaults() sets, unsets and survives a restart", {
  sf  <- local_engine()
  old <- sf$set_defaults(movetime = 50, multipv = 2, `Skill Level` = 3)
  expect_identical(old, list(movetime = NULL, multipv = NULL, skill_level = NULL))
  expect_identical(sf$defaults, list(movetime = 50, multipv = 2, skill_level = 3))

  sf$restart()
  expect_identical(sf$defaults, list(movetime = 50, multipv = 2, skill_level = 3))
  expect_identical(sf$get_option("MultiPV"), 2)

  expect_identical(sf$set_defaults(old), list(movetime = 50, multipv = 2, skill_level = 3))
  expect_identical(sf$defaults, list())
  expect_identical(sf$get_option("Skill Level"), 20)
  expect_identical(sf$set_defaults(), list())
})

test_that("position() tracks FEN and side to move", {
  sf <- local_engine()
  sf$position(moves = c("e2e4", "e7e5", "g1f3"))
  expect_identical(sf$stm, "b")
  expect_match(sf$fen, "^rnbqkbnr/pppp1ppp/8/4p3/4P3/5N2/PPPP1PPP/RNBQKB1R b KQkq - 1 2")

  fen <- "r1bqkbnr/pppp1ppp/2n5/1B2p3/4P3/5N2/PPPP1PPP/RNBQK2R b KQkq - 3 3"
  sf$position(fen = fen)
  expect_identical(sf$fen, fen)
  expect_identical(sf$stm, "b")
})

test_that("an illegal move is an error, whatever the engine version", {
  sf <- local_engine()
  err <- tryCatch(
    sf$position(moves = c("e2e4", "e2e4")),
    stockfishR_error = function(e) e
  )
  # Stockfish <= 16 ignores the move (we detect that); 17+ exits, and
  # $position() restarts it. Either way: the same error, a live engine.
  expect_s3_class(err, "stockfishR_illegal_move")
  expect_identical(err$index, 2L)
  expect_true(sf$is_alive())
  expect_identical(sf$get_option("Hash"), 16)   # options survive a restart
  expect_length(sf$legal_moves(), 20)
})

test_that("legal_moves() and in_check() reflect the position", {
  sf <- local_engine()
  expect_length(sf$legal_moves(), 20)
  expect_false(sf$in_check())
  sf$position(moves = c("f2f3", "e7e5", "g2g4", "d8h4"))   # fool's mate
  expect_true(sf$in_check())
  expect_length(sf$legal_moves(), 0)
})

test_that("go() needs a limit and returns an sf_search", {
  sf <- local_engine()
  expect_error(sf$go(), class = "stockfishR_bad_argument")

  res <- sf$analyse(moves = c("e2e4", "e7e5"), depth = 8)
  expect_s3_class(res, "sf_search")
  expect_match(res$bestmove, "^[a-h][1-8][a-h][1-8][qrbn]?$")
  expect_equal(nrow(res$final), 1)
  expect_identical(res$final$move, res$bestmove)
  expect_false(is.na(res$final$san))
  expect_identical(res$final$score_gap, 0)
  expect_true(nrow(res$info) >= 8)
  expect_identical(res$info$score_white, res$info$score)  # White to move
  expect_identical(as.data.frame(res), res$final)
  expect_output(print(res), "bestmove")
})

test_that("a bound the engine would read as \"no limit\" is an error, not an endless search", {
  sf <- local_engine()
  # Each of these would reach Stockfish as 0 or unreadable, so the search
  # would never end; they must fail at once, before anything is sent
  bad <- list(
    list(depth = 0),
    list(depth = NA),
    list(depth = 0.5),
    list(depth = c(5, 6)),
    list(nodes = -1),
    list(nodes = Inf),
    list(movetime = "100"),
    list(mate = 0),
    list(depth = 5, timeout = 0)
  )
  for (args in bad) {
    t0 <- Sys.time()
    expect_error(do.call(sf$go, args), class = "stockfishR_bad_argument")
    expect_lt(as.numeric(difftime(Sys.time(), t0, units = "secs")), 2)
  }
  expect_error(sf$analyse(depth = 0), "positive whole number", class = "stockfishR_bad_argument")
  expect_error(sf$set_defaults(depth = 2.5), class = "stockfishR_bad_argument")
  expect_error(analyse(depth = 0, engine = sf), class = "stockfishR_bad_argument")
  expect_error(analyse_game(c("e4", "e5"), nodes = 0, engine = sf), class = "stockfishR_bad_argument")

  # The engine is untouched and still answers; timeout needn't be whole
  res <- sf$go(depth = 3, timeout = 2.5)
  expect_s3_class(res, "sf_search")
})

test_that("score_white flips the score when Black is to move", {
  sf  <- local_engine()
  res <- sf$analyse(moves = "e2e4", depth = 6)
  expect_identical(res$info$score_white, -res$info$score)
})

test_that("searches carry the engine's own win/draw/loss probabilities", {
  sf <- local_engine()
  if (!"UCI_ShowWDL" %in% sf$options$name) skip("Engine has no UCI_ShowWDL")

  # On by default, without counting as a setting the user made
  expect_identical(sf$get_option("UCI_ShowWDL"), TRUE)
  expect_null(sf$defaults$uci_showwdl)
  expect_identical(sf$options$default[sf$options$name == "UCI_ShowWDL"], "true")

  res <- sf$analyse(moves = c("e2e4", "e7e5"), depth = 8, multipv = 2)
  f   <- res$final
  expect_true(all(f$win >= 0 & f$win <= 1 & f$draw >= 0 & f$loss >= 0))
  expect_equal(f$win + f$draw + f$loss, c(1, 1), tolerance = 0.002)

  # Off for one search: no WDL, and back on afterwards
  off <- sf$analyse(depth = 4, uci_showwdl = FALSE)
  expect_true(all(is.na(c(off$final$win, off$final$draw, off$final$loss))))
  expect_identical(sf$get_option("UCI_ShowWDL"), TRUE)

  # Off as a default: listed as one, kept by restart(), and unsetting it
  # puts back stockfishR's default (on)
  sf$set_defaults(uci_showwdl = FALSE)
  expect_identical(sf$defaults$uci_showwdl, FALSE)
  sf$restart()
  expect_true(is.na(sf$analyse(depth = 4)$final$win))
  sf$set_defaults(uci_showwdl = NULL)
  expect_false(is.na(sf$analyse(depth = 4)$final$win))
})

test_that("MultiPV gives one final row per line, best first", {
  sf <- local_engine(multipv = 3)
  res <- sf$go(depth = 8)
  expect_identical(res$final$multipv, 1:3)
  expect_length(unique(res$final$move), 3)
  expect_true(all(res$final$score_gap <= 0))
})

test_that("searchmoves restricts the root moves and is checked", {
  sf  <- local_engine()
  res <- sf$go(depth = 6, searchmoves = c("a2a3", "h2h3"))
  expect_true(res$bestmove %in% c("a2a3", "h2h3"))
  expect_error(sf$go(depth = 6, searchmoves = "e2e5"), class = "stockfishR_illegal_move")
})

test_that("compare_moves() ranks candidates and restores MultiPV", {
  sf  <- local_engine()
  res <- sf$compare_moves(c("a3", "h3"), depth = 8)
  expect_true(nrow(res$final) %in% 2:3)     # + the engine's best move, if different
  expect_true(all(c("a2a3", "h2h3") %in% res$final$move))
  expect_identical(res$final$requested, res$final$move %in% c("a2a3", "h2h3"))
  expect_identical(sf$get_option("MultiPV"), 1)
  expect_error(sf$compare_moves(), "candidates")   # required
  expect_error(sf$compare_moves(character()), class = "stockfishR_bad_argument")
  expect_error(sf$compare_moves("e5"), class = "stockfishR_illegal_move")
})

test_that("results are reproducible with one thread, a node limit and a cleared hash", {
  sf <- local_engine()
  run_once <- function() {
    sf$new_game()
    sf$analyse(moves = c("e2e4", "c7c5"), nodes = 50000)$final[c("score", "pv")]
  }
  expect_identical(run_once(), run_once())
})

test_that("a timed-out search is stopped and the engine stays usable", {
  sf <- local_engine()
  expect_error(sf$go(depth = 60, timeout = 0.5), class = "stockfishR_timeout")
  expect_true(sf$is_alive())
  res <- sf$go(depth = 4)                    # not confused by the old search
  expect_true(all(res$info$depth <= 4))
})

test_that("checkmate and stalemate return bestmove (none)", {
  sf  <- local_engine()
  res <- sf$analyse(fen = "R5k1/5ppp/8/8/8/8/5PPP/6K1 b - - 1 1", depth = 5)
  expect_identical(res$bestmove, "(none)")
  expect_identical(res$final$score_type, "mate")
  expect_identical(res$final$score, 0)
})

test_that("quit() stops the engine and restart() brings it back with its options", {
  sf <- local_engine(multipv = 2)
  sf$quit()
  expect_false(sf$is_alive())
  expect_error(sf$go(depth = 1), class = "stockfishR_engine_dead")
  expect_no_error(sf$quit())                 # idempotent
  sf$restart()
  expect_true(sf$is_alive())
  expect_identical(sf$get_option("MultiPV"), 2)
  expect_equal(nrow(sf$go(depth = 4)$final), 2)
})

test_that("a missing binary is a clear error", {
  expect_error(Stockfish$new(path = tempfile()), class = "stockfishR_no_engine")
  expect_error(Stockfish$new(path = tempdir()), class = "stockfishR_no_engine")   # a folder
})

test_that("$analyse() and $compare_moves() take one-off UCI options", {
  sf <- local_engine()
  expect_identical(sf$get_option("MultiPV"), 1)

  res <- sf$analyse(moves = "e2e4", depth = 6, multipv = 3)
  expect_equal(nrow(res$final), 3)
  expect_identical(sf$get_option("MultiPV"), 1)        # put back

  res <- sf$analyse(depth = 4, `Skill Level` = 3, hash = 32)
  expect_identical(sf$get_option("Skill Level"), 20)
  expect_identical(sf$get_option("Hash"), 16)

  # ... also after an error
  expect_error(sf$analyse(multipv = 2), class = "stockfishR_bad_argument")   # no limit
  expect_identical(sf$get_option("MultiPV"), 1)

  res <- sf$compare_moves(c("e4", "d4"), depth = 4, threads = 1, skill_level = 5)
  expect_true(all(c("e2e4", "d2d4") %in% res$final$move))
  expect_identical(sf$get_option("Skill Level"), 20)
  expect_error(sf$compare_moves("e4", depth = 4, multipv = 3), "MultiPV")
  expect_error(sf$analyse(depth = 4, depht = 5), "depht", class = "stockfishR_bad_argument")
})

test_that("printing the engine draws its position", {
  sf <- local_engine()
  sf$position(moves = c("f2f3", "e7e5", "g2g4", "d8h4"))
  out <- capture.output(print(sf))
  expect_match(out[1], "^<Stockfish> ")
  expect_true(any(grepl("^  fen:  rnb1kbnr/", out)))
  expect_true("  8  r n b . k b n r" %in% out)
  expect_true("     a b c d e f g h" %in% out)
  expect_true(any(grepl("White to move, in check", out)))
  expect_true("  1  R N B Q K B N R" %in% out)
  flipped <- capture.output(print(sf, flip = TRUE))
  rank_rows <- grep("^  [1-8]  ", flipped, value = TRUE)
  expect_identical(rank_rows[1], "  1  R N B K Q B N R")
})

test_that("printing the engine doesn't show its path", {
  sf  <- local_engine()
  out <- capture.output(print(sf))
  expect_false(any(grepl("path", out, fixed = TRUE)))
  expect_false(any(grepl(sf$path, out, fixed = TRUE)))
})
