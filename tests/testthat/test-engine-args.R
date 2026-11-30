# Engine options passed through the wrappers (R/engine-args.R).

ruy <- c("e2e4", "e7e5", "g1f3", "b8c6", "f1b5")

test_that("names are normalised for matching and as argument names", {
  expect_identical(arg_key(c("Skill Level", "skill_level", "skill.level")), rep("skilllevel", 3))
  expect_identical(arg_key("UCI_Elo"), arg_key("uci_elo"))
  expect_identical(arg_name(c("MultiPV", "Skill Level", "UCI_Elo")), c("multipv", "skill_level", "uci_elo"))
})

test_that("search limits are the formals of $go()", {
  expect_true(all(c("depth", "nodes", "movetime", "mate", "searchmoves", "timeout") %in% search_limit_names()))
})

test_that("split_engine_args() sorts limits from options", {
  sf <- local_engine()
  x  <- split_engine_args(sf, list(depth = 8, multipv = 3, `skill level` = 5, uci_elo = 1500))
  expect_identical(x$limits, list(depth = 8))
  expect_identical(x$options, list(MultiPV = 3, `Skill Level` = 5, UCI_Elo = 1500))

  expect_identical(split_engine_args(sf, list()), list(limits = list(), options = list()))
  expect_error(split_engine_args(sf, list(8)), class = "stockfishR_bad_argument")
  expect_error(split_engine_args(sf, list(depht = 8)), "depht", class = "stockfishR_bad_argument")
  expect_error(split_engine_args(sf, list(clear_hash = TRUE)), "button", class = "stockfishR_bad_argument")
  expect_error(split_engine_args(sf, list(MultiPV = 2, multipv = 3)), "more than once")
})

test_that("local_engine_options() sets options until the caller returns", {
  sf <- local_engine()
  f  <- function() {
    local_engine_options(sf, list(MultiPV = 3, Threads = 1))
    sf$get_option("MultiPV")
  }
  expect_identical(f(), 3)
  expect_identical(sf$get_option("MultiPV"), 1)

  # ... and on error too
  g <- function() {
    local_engine_options(sf, list(MultiPV = 2))
    stop("boom")
  }
  expect_error(g(), "boom")
  expect_identical(sf$get_option("MultiPV"), 1)

  # Options already at the value are left alone, so nothing is restored
  h <- function() local_engine_options(sf, list(Threads = 1))
  expect_identical(h(), list())
})

test_that("wrappers take engine options per call", {
  sf  <- local_engine()
  res <- analyse(moves = ruy, depth = 6, multipv = 3, engine = sf)
  expect_equal(nrow(res$final), 3)
  expect_identical(sf$get_option("MultiPV"), 1)   # not sticky

  ev <- evaluate(moves = ruy, depth = 6, multipv = 2, engine = sf)
  expect_equal(nrow(ev), 1)
  expect_type(best_move(moves = ruy, depth = 6, multipv = 2, engine = sf), "character")

  expect_error(analyse(moves = ruy, depth = 6, multipvv = 3, engine = sf), class = "stockfishR_bad_argument")
  expect_identical(sf$get_option("MultiPV"), 1)
})

test_that("a persistent option is used and kept", {
  sf <- local_engine()
  sf$set_option("MultiPV", 2)
  expect_equal(nrow(analyse(moves = ruy, depth = 6, engine = sf)$final), 2)
  expect_equal(nrow(analyse(moves = ruy, depth = 6, multipv = 4, engine = sf)$final), 4)
  expect_identical(sf$get_option("MultiPV"), 2)
})

test_that("engine_options() lists the engine's options with current values", {
  sf <- local_engine()
  sf$set_option("MultiPV", 2)
  eo <- engine_options(engine = sf)
  expect_s3_class(eo, "data.frame")
  expect_named(eo, c("name", "arg", "type", "value", "default", "min", "max", "vars"))
  expect_identical(eo$value[eo$name == "MultiPV"], "2")
  expect_identical(eo$arg[eo$name == "MultiPV"], "multipv")
  expect_true(is.na(eo$value[eo$name == "Clear Hash"]))

  # Every listed `arg` is accepted by the wrappers
  settable <- eo$type != "button"
  args     <- stats::setNames(as.list(rep(1, sum(settable))), eo$arg[settable])
  expect_identical(names(split_engine_args(sf, args)$options), eo$name[settable])
})

test_that("analyse_game() and analyse_move_scores() take engine options", {
  sf <- local_engine()
  rv <- analyse_game(ruy[1:2], depth = 4, multipv = 2, progress = FALSE, engine = sf)
  expect_identical(attr(rv, "options"), list(MultiPV = 2))
  expect_identical(attr(rv, "limits"), list(depth = 4))
  expect_identical(sf$get_option("MultiPV"), 1)

  ms <- analyse_move_scores(ruy[1:2], depth = 2, hash = 32, progress = FALSE, engine = sf)
  expect_identical(attr(ms, "options"), list(MultiPV = 256, Hash = 32))
  expect_identical(sf$get_option("Hash"), 16)
  expect_identical(sf$get_option("MultiPV"), 1)
})

test_that("wrappers list the common engine arguments as NULL formals", {
  wrappers <- list(analyse, analyse_moves, best_move, evaluate, analyse_game, analyse_move_scores, play_engine)
  for (f in wrappers) {
    fm <- formals(f)
    expect_true(all(c("depth", "nodes", "movetime", "threads", "hash", "...") %in% names(fm)))
    common <- intersect(engine_formals, names(fm))
    defaults <- lapply(fm[setdiff(common, "multipv")], eval)
    expect_true(all(vapply(defaults, is.null, TRUE)))
  }
  expect_identical(formals(analyse_move_scores)$multipv, 256)
})

test_that("engine_args() merges formals and dots, and catches clashes", {
  sf <- local_engine()
  f  <- function(depth = NULL, multipv = NULL, ...) engine_args(sf, ...)
  expect_identical(f(depth = 4, multipv = 2, hash = 32), list(limits = list(depth = 4), options = list(MultiPV = 2, Hash = 32)))
  expect_identical(f(nodes = 100), list(limits = list(nodes = 100), options = list()))
  expect_error(f(depth = 4, multipv = 2, MultiPV = 3), "more than once")
  expect_error(analyse(moves = ruy, depth = 4, multipv = 2, MultiPV = 3, engine = sf), "more than once")
})
