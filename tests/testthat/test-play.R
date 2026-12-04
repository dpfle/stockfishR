# play_engine(), driven by a scripted input function.

# An input function that replays `lines` in order, and records the prompts.
scripted <- function(lines) {
  i <- 0
  function(prompt) {
    i <<- i + 1
    if (i > length(lines)) stop("script ran out")
    lines[[i]]
  }
}

test_that("a scripted game reaches mate, accepting SAN and UCI", {
  sf  <- local_engine()
  local_quiet_fallbacks()   # no limit given: nodes = 1e5
  fen <- "6k1/5ppp/8/8/8/8/5PPP/R5K1 w - - 0 1"
  out <- NULL
  expect_output(out <- play_engine("white", fen = fen, input = scripted("Ra8"), engine = sf), "checkmate")
  expect_identical(out$san, "Ra8#")
  expect_identical(out$result, "1-0")
  expect_match(out$pgn, '[White "You"]', fixed = TRUE)

  expect_output(out2 <- play_engine("white", fen = fen, input = scripted("a1a8"), engine = sf))
  expect_identical(out2$uci, "a1a8")
})

test_that("bad input, `moves` and `undo` don't play a move; `resign` ends it", {
  sf  <- local_engine()
  out <- NULL
  expect_output(
    out <- play_engine(
      "white",
      input  = scripted(c("e5", "moves", "e4", "undo", "d4", "resign")),
      depth  = 2,
      engine = sf
    ),
    "isn't a legal move"
  )
  expect_identical(out$result, "0-1")
  expect_length(out$uci, 2)                 # d4 and the engine's reply
  expect_identical(out$uci[1], "d2d4")
})

test_that("the engine plays White when you are Black, and its strength is restored", {
  sf  <- local_engine()
  out <- NULL
  expect_output(
    out <- play_engine("black", elo = 1500, input = scripted("quit"), depth = 2, engine = sf),
    "Stockfish plays"
  )
  expect_length(out$uci, 1)
  expect_identical(out$result, "1-0")
  expect_false(sf$get_option("UCI_LimitStrength"))
})

test_that("play_engine() at the console needs an interactive session", {
  # readline() returns "" at once when R isn't interactive, so the game
  # would ask for a move forever
  local_mocked_bindings(is_interactive = function() FALSE)
  expect_error(play_engine(engine = NULL), "interactive", class = "stockfishR_bad_argument")
})
