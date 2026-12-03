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

  ev <- position_eval(moves = ruy, depth = 6, multipv = 2, engine = sf)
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

test_that("sf_options() lists limits and the engine's options", {
  sf <- local_engine()
  so <- sf_options(engine = sf)
  expect_s3_class(so, "data.frame")
  expect_named(so, c("arg", "name", "kind", "value", "default", "type", "min", "max", "vars"))
  expect_identical(so$arg[so$kind == "limit"], c("depth", "nodes", "movetime", "mate", "timeout"))
  expect_identical(so$default[so$arg == "timeout"], "3600")
  expect_identical(so$name[so$arg == "multipv"], "MultiPV")
  expect_identical(so$default[so$arg == "multipv"], "1")
  expect_true(is.na(so$value[so$arg == "hash"]))         # 16 is the engine's own default
  expect_true(is.na(so$value[so$arg == "depth"]))
  expect_false("Clear Hash" %in% so$name)               # buttons left out

  # Every listed `arg` is accepted by the search functions
  args <- stats::setNames(as.list(rep(1, nrow(so))), so$arg)
  sp   <- split_engine_args(sf, args)
  expect_identical(c(names(sp$limits), names(sp$options)), so$name)
})

test_that("sf_options() sets, reports and undoes the engine's defaults", {
  sf  <- local_engine()
  old <- sf_options(depth = 5, multipv = 2, engine = sf)
  expect_identical(old, list(depth = NULL, multipv = NULL))
  expect_identical(sf$defaults, list(depth = 5, multipv = 2))

  so <- sf_options(engine = sf)
  expect_identical(so$value[so$arg %in% c("depth", "multipv")], c("5", "2"))

  # Defaults are used ...
  res <- analyse(moves = ruy, engine = sf)
  expect_equal(nrow(res$final), 2)
  expect_equal(max(res$info$depth), 5)

  # ... a per-call value wins for that call only ...
  expect_equal(nrow(analyse(moves = ruy, multipv = 3, engine = sf)$final), 3)
  expect_identical(sf$get_option("MultiPV"), 2)
  expect_equal(nrow(analyse(moves = ruy, engine = sf)$final), 2)

  # ... and a per-call bound replaces the default bounds
  res <- analyse(moves = ruy, nodes = 2000, engine = sf)
  expect_lt(max(res$info$nodes), 10000)

  prev <- sf_options(old, engine = sf)
  expect_identical(prev, list(depth = 5, multipv = 2))
  expect_identical(sf$defaults, list())
  expect_identical(sf$get_option("MultiPV"), 1)         # the engine's own default
  # With no limit left anywhere, the wrapper's fallback applies
  local_quiet_fallbacks()
  expect_s3_class(analyse(moves = ruy, engine = sf), "sf_search")
})

test_that("sf_options() edits the shared engine's defaults only", {
  skip_if_no_engine()
  withr::defer(sf_set_default(NULL))
  sf_set_default(NULL)
  withr::local_options(stockfishR.defaults = list(threads = 1, hash = 32, depth = 3))
  expect_identical(sf_default()$defaults, list(depth = 3, hash = 32))

  other <- local_engine()
  old   <- sf_options(multipv = 2)
  expect_identical(sf_default()$get_option("MultiPV"), 2)
  expect_identical(other$get_option("MultiPV"), 1)
  sf_options(old)
  expect_identical(sf_default()$defaults, list(depth = 3, hash = 32))
})

test_that("sf_options() checks names and values", {
  sf <- local_engine()
  expect_error(sf_options(multipvv = 2, engine = sf), class = "stockfishR_bad_argument")
  expect_error(sf_options(multipv = 0, engine = sf), "from 1 to", class = "stockfishR_bad_argument")
  expect_error(sf_options(uci_showwdl = "yes", engine = sf), "TRUE or FALSE")
  expect_error(sf_options(searchmoves = "e2e4", engine = sf), "can't be a default")
  expect_error(sf_options(depth = -1, engine = sf), "positive")
  expect_error(sf_options(depth = 2, depth = 3, engine = sf), "more than once")
  expect_identical(sf$defaults, list())
})

test_that("engine_args() merges the engine's default limits, call bounds first", {
  sf <- local_engine()
  sf$set_defaults(nodes = 500, timeout = 60)
  args <- local({
    f <- function(depth = NULL, ...) engine_args(sf, ...)
    f()
  })
  expect_identical(args$limits, list(nodes = 500, timeout = 60))
  args <- local({
    f <- function(depth = NULL, ...) engine_args(sf, ...)
    f(depth = 3)
  })
  expect_identical(args$limits, list(timeout = 60, depth = 3))
})

test_that("analyse_game() and rank_moves() take engine options", {
  sf <- local_engine()
  rv <- analyse_game(ruy[1:2], depth = 4, multipv = 2, progress = FALSE, engine = sf)
  expect_identical(attr(rv, "options"), list(MultiPV = 2))
  expect_identical(attr(rv, "limits"), list(depth = 4))
  expect_identical(sf$get_option("MultiPV"), 1)

  ms <- rank_moves(ruy[1:2], depth = 2, hash = 32, progress = FALSE, engine = sf)
  expect_identical(attr(ms, "options"), list(MultiPV = 256, Hash = 32))
  expect_identical(sf$get_option("Hash"), 16)
  expect_identical(sf$get_option("MultiPV"), 1)
})

test_that("wrappers list the common engine arguments as NULL formals", {
  wrappers <- list(analyse, compare_moves, best_move, position_eval, analyse_game, rank_moves, play_engine)
  for (f in wrappers) {
    fm <- formals(f)
    expect_true(all(c("depth", "nodes", "movetime", "threads", "hash", "...") %in% names(fm)))
    common <- intersect(engine_formals, names(fm))
    defaults <- lapply(fm[setdiff(common, "multipv")], eval)
    expect_true(all(vapply(defaults, is.null, TRUE)))
  }
  expect_identical(formals(rank_moves)$multipv, 256)
})

test_that("engine_args() merges formals and dots, and catches clashes", {
  sf <- local_engine()
  f  <- function(depth = NULL, multipv = NULL, ...) engine_args(sf, ...)
  expect_identical(f(depth = 4, multipv = 2, hash = 32), list(limits = list(depth = 4), options = list(MultiPV = 2, Hash = 32)))
  expect_identical(f(nodes = 100), list(limits = list(nodes = 100), options = list()))
  expect_error(f(depth = 4, multipv = 2, MultiPV = 3), "more than once")
  expect_error(analyse(moves = ruy, depth = 4, multipv = 2, MultiPV = 3, engine = sf), "more than once")
})

test_that("use_fallback_limit() adds the fallback only when no bound is given", {
  withr::defer(the$fallback_shown <- character())
  the$fallback_shown <- "search"   # already announced: no message

  expect_identical(
    use_fallback_limit(list(), "search", "analyse"),
    fallback_limits$search
  )
  expect_identical(
    use_fallback_limit(list(timeout = 60), "search", "analyse"),
    c(list(timeout = 60), fallback_limits$search)
  )
  expect_identical(use_fallback_limit(list(depth = 8), "search", "analyse"), list(depth = 8))
  expect_identical(use_fallback_limit(list(mate = 2), "review", "analyse_game"), list(mate = 2))
})

test_that("the fallback message is classed and shown once per session per kind", {
  withr::defer(the$fallback_shown <- character())
  the$fallback_shown <- character()

  expect_message(
    use_fallback_limit(list(), "search", "analyse"),
    "movetime = 1000",
    class = "stockfishR_fallback"
  )
  expect_message(use_fallback_limit(list(), "search", "best_move"), NA)   # once only
  expect_message(use_fallback_limit(list(), "play", "play_engine"), "nodes = 100000")
  expect_message(use_fallback_limit(list(depth = 4), "review", "analyse_game"), NA)
})

test_that("fallback_doc() gives the fallbacks as R code for the help pages", {
  expect_identical(fallback_doc("search"), "`movetime = 1000` (1 second)")
  expect_identical(fallback_doc("review"), "`depth = 18`")
  expect_identical(fallback_doc("play"), "`nodes = 100000`")
})

test_that("startup_message() is NULL with an engine and points to install_stockfish() without", {
  local_mocked_bindings(stockfish_path = function(...) NA_character_)
  expect_match(startup_message(), "No Stockfish engine found")
  expect_match(startup_message(), "install_stockfish()", fixed = TRUE)

  local_mocked_bindings(stockfish_path = function(...) {
    sf_abort("The STOCKFISH_PATH is set to 'nope', but no file exists there.", class = "stockfishR_no_engine")
  })
  expect_match(startup_message(), "^The STOCKFISH_PATH is set")

  exe <- withr::local_tempfile()
  file.create(exe)
  local_mocked_bindings(stockfish_path = function(...) exe)
  expect_null(startup_message())
})

test_that("settings can be spliced from an unnamed list", {
  expect_identical(
    splice_settings(list(list(depth = 4, hash = NULL), multipv = 2)),
    list(depth = 4, hash = NULL, multipv = 2)
  )
  expect_identical(splice_settings(list()), list())
})

test_that("engine options named like a function argument are flagged", {
  reserved <- reserved_arg_names()
  expect_true(all(c("fen", "moves", "engine", "progress", "path", "depth", "timeout") %in% reserved))
  expect_false(any(c("multipv", "threads", "hash", "...") %in% reserved))

  fake <- data.frame(
    name             = c("Threads", "Fen", "Clear Hash", "Engine"),
    type             = c("spin", "string", "button", "check"),
    stringsAsFactors = FALSE
  )
  expect_warning(warn_option_clashes(fake, "Fishy 1"), "`Fen`, `Engine`", class = "stockfishR_option_clash")
  expect_no_warning(warn_option_clashes(fake[c(1, 3), ], "Fishy 1"))
})

test_that("the real engine's options don't clash with any argument", {
  sf <- local_engine()
  expect_no_warning(warn_option_clashes(sf$options, sf$id))
})
