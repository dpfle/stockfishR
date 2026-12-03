# Function-style wrappers over the Stockfish methods.
#
# `sf$analyse(...)` is the natural call when you hold an engine object, but
# in a script or a pipeline it's nicer to write `analyse(...)` and let the
# shared default engine do the work. Every search wrapper here
#
#   * takes the position first (`fen`, `moves`), then the common search
#     limits and engine options as named formals (default `NULL`, "not
#     given"), then `...` for any other limit or option, and
#     `engine = sf_default()` last, so the engine is only ever passed by
#     name;
#   * collects those with engine_args() and applies the options with
#     local_engine_options() (both in engine-args.R), then does nothing but
#     call the matching method, so the method's documentation is the
#     reference for behaviour.
#
# Note that the wrappers set the engine's position, exactly as the methods
# do: after `analyse(moves = m)` the engine is in the position after `m`.

#' Search a position
#'
#' @description
#' Function-style versions of the [Stockfish] search methods, using the
#' shared engine from [sf_default()] unless another is passed:
#'
#' * `analyse_position()` calls `engine$analyse()`: set a position and
#'   search it. `analyse()` and `analyse_fen()` are other names for the
#'   same function.
#' * `compare_moves()` calls `engine$compare_moves()`: score a set of
#'   candidate moves in one position against each other (and the engine's
#'   best move).
#' * `best_move()` returns just the engine's chosen move.
#' * `position_eval()` returns the score of the position as a one-row data frame.
#'
#' @details
#' **Search limits** (`depth`, `nodes`, `movetime`, and `mate`,
#' `searchmoves`, `timeout` in `...`) are passed to `$go()`. If none of
#' `depth`, `nodes`, `movetime` or `mate` is given, here or as an engine
#' default, the search uses `r fallback_doc("search")`, and the first time
#' that happens in a session a message says so. For reproducible results
#' give `depth` or `nodes`: a `movetime` search reaches a different depth
#' on a different (or busier) machine. **Engine options** (`multipv`,
#' `threads`, `hash`, and any other UCI option in `...`) apply to this call
#' only: the engine's previous values are restored when it returns, even on
#' error.
#'
#' Every argument here applies to this call only. An argument left `NULL`
#' falls back to the engine's default: set with [sf_options()] for the
#' shared engine, or given to `Stockfish$new()` or `$set_defaults()` for
#' your own. [sf_options()] also lists every argument the engine accepts.
#' The engine used is the shared one from [sf_default()] unless `engine` is
#' given.
#'
#' @param fen FEN of the starting position, or `NULL` for the standard
#'   starting position.
#' @param moves Moves played from `fen`, in SAN (e.g. `c("e4", "e5")`)
#'   or UCI (e.g. `c("e2e4", "e7e5")`).
#' @param depth Search depth, in plies.
#' @param nodes Number of positions to search.
#' @param movetime Time to search, in milliseconds. If no search limit is
#'   given (here or as the engine's default), `r fallback_doc("search")`.
#' @param multipv Number of lines (principal variations) to report, best
#'   first. Engine option `MultiPV`.
#' @param threads Number of search threads. Engine option `Threads`.
#'   Results are reproducible only with 1.
#' @param hash Hash table size in MB. Engine option `Hash`. Changing it
#'   clears the table.
#' @param ... Other search limits (`mate`, `searchmoves`, `timeout`; see
#'   `$go()` in [Stockfish]) and other engine options by name, e.g.
#'   `skill_level = 5` or `uci_showwdl = FALSE`. Names are matched ignoring
#'   case, spaces and underscores; see [sf_options()].
#' @param progress Whether to show a progress bar if the search runs for
#'   more than a couple of seconds (interactive sessions only). Defaults to
#'   the `stockfishR.progress` option, `TRUE` if unset; see
#'   [stockfishR-progress].
#' @param engine A [Stockfish] object. Defaults to the shared engine from
#'   [sf_default()].
#' @return
#' * `analyse()`, `compare_moves()`: an [sf_search] object.
#' * `best_move()`: a single string, the best move in SAN (or UCI), or `NA`
#'   when there is none (checkmate or stalemate).
#' * `position_eval()`: a one-row data frame with the side to move (`stm`), the
#'   score from the side to move's view (`score_type`, `score`), the same
#'   score from White's view (`score_white`), the engine's win/draw/loss
#'   probabilities for the side to move (`win`, `draw`, `loss`; see
#'   [sf_search]), the search `depth`, the best move (`bestmove`, UCI) and
#'   the position's `fen`.
#' @seealso [legal_moves()] and [fen_after()] for position queries;
#'   [sf_options()] to list arguments and set defaults.
#' @export
#' @examplesIf !is.na(stockfish_path(required = FALSE))
#' ruy <- c("e4", "e5", "Nf3", "Nc6", "Bb5")   # or UCI: c("e2e4", "e7e5", ...)
#' analyse_position(moves = ruy, depth = 12)
#' analyse(moves = ruy, depth = 12, multipv = 3)   # same function; top three lines
#' best_move(moves = ruy, depth = 12)                    # SAN, e.g. "a6"
#' best_move(moves = ruy, depth = 12, notation = "uci")   # e.g. "a7a6"
#' position_eval(moves = ruy, depth = 12)
#' compare_moves(c("a6", "Nf6", "f5"), moves = ruy, depth = 10)
analyse_position <- function(
  fen      = NULL,
  moves    = character(),
  depth    = NULL,
  nodes    = NULL,
  movetime = NULL,
  multipv  = NULL,
  threads  = NULL,
  hash     = NULL,
  ...,
  progress = getOption("stockfishR.progress", TRUE),
  engine   = sf_default()
) {
  fn <- caller_name(sys.call(), "analyse_position")
  search_position(engine, fen, moves, engine_args(engine, ...), fn, progress)
}

#' @rdname analyse_position
#' @export
analyse <- analyse_position

#' @rdname analyse_position
#' @export
analyse_fen <- analyse_position

#' @rdname analyse_position
#' @param candidates Candidate moves for `compare_moves()`: each an
#'   alternative from the same position (not a sequence), in SAN (e.g.
#'   `c("a6", "Nf6")`) or UCI (e.g. `c("a7a6", "g8f6")`), mixed if you
#'   like. The position itself is `fen` plus `moves`, as for the other
#'   functions here.
#' @param include_best Whether `compare_moves()` adds the engine's own best
#'   move to the candidates, so `score_gap` is measured against it.
#'   (`compare_moves()` sets `MultiPV` itself, to the number of candidates,
#'   so it has no `multipv` argument.)
#' @export
compare_moves <- function(
  candidates,
  fen          = NULL,
  moves        = character(),
  include_best = TRUE,
  depth        = NULL,
  nodes        = NULL,
  movetime     = NULL,
  threads      = NULL,
  hash         = NULL,
  ...,
  progress     = getOption("stockfishR.progress", TRUE),
  engine       = sf_default()
) {
  args <- engine_args(engine, ...)
  local_engine_options(engine, args$options)
  do.call(
    engine$compare_moves,
    c(
      list(
        candidates   = candidates,
        fen          = fen,
        moves        = moves,
        include_best = include_best,
        progress     = progress
      ),
      use_fallback_limit(args$limits, "search", "compare_moves")
    )
  )
}

#' @rdname analyse_position
#' @param notation `"san"` (the default) or `"uci"`, for `best_move()`.
#'   Code that works with the engine should take `res$bestmove` (UCI) from
#'   [analyse()] rather than convert SAN back.
#' @export
best_move <- function(
  fen      = NULL,
  moves    = character(),
  depth    = NULL,
  nodes    = NULL,
  movetime = NULL,
  multipv  = NULL,
  threads  = NULL,
  hash     = NULL,
  ...,
  notation = c("san", "uci"),
  progress = getOption("stockfishR.progress", TRUE),
  engine   = sf_default()
) {
  notation <- match.arg(notation)
  res      <- search_position(
    engine,
    fen,
    moves,
    engine_args(engine, ...),
    "best_move",
    progress
  )
  if (identical(res$bestmove, "(none)")) return(NA_character_)
  if (notation == "uci") return(res$bestmove)

  # `final$san` already holds each line's first move in SAN. The best move
  # is normally the first line's, but look it up by value to be safe.
  hit <- match(res$bestmove, res$final$move)
  if (!is.na(hit)) return(res$final$san[hit])
  uci_to_san(res$bestmove, fen = fen, moves = moves, engine = engine)
}

#' @rdname analyse_position
#' @export
position_eval <- function(
  fen      = NULL,
  moves    = character(),
  depth    = NULL,
  nodes    = NULL,
  movetime = NULL,
  multipv  = NULL,
  threads  = NULL,
  hash     = NULL,
  ...,
  progress = getOption("stockfishR.progress", TRUE),
  engine   = sf_default()
) {
  res <- search_position(engine, fen, moves, engine_args(engine, ...), "position_eval", progress)
  top <- res$final[1L, , drop = FALSE]
  data.frame(
    stm              = engine$stm,
    score_type       = top$score_type,
    score            = top$score,
    score_white      = top$score_white,
    win              = top$win,
    draw             = top$draw,
    loss             = top$loss,
    depth            = top$depth,
    bestmove         = res$bestmove,
    fen              = engine$fen,
    stringsAsFactors = FALSE
  )
}

# The name a wrapper was called by, e.g. "analyse" or "stockfishR::analyse"
# for analyse_position(), so that messages use the name the user typed.
# `default` when called some other way (e.g. through do.call()).
caller_name <- function(call, default) {
  f <- call[[1L]]
  if (is.name(f) || (is.call(f) && identical(f[[1L]], as.name("::")))) deparse(f) else default
}

# Set the position and search it with the options in `args` (from
# engine_args()) for this call only, falling back to the default search
# limit if there is none. `fn` names the calling wrapper, for the fallback
# message. Shared by analyse(), best_move(), position_eval() and threats().
search_position <- function(engine, fen, moves, args, fn, progress) {
  limits <- use_fallback_limit(args$limits, "search", fn)
  local_engine_options(engine, args$options)
  do.call(
    engine$analyse,
    c(list(fen = fen, moves = moves), limits, list(progress = progress))
  )
}

#' Query a position
#'
#' @description
#' Small questions about a position, answered by the engine's own move
#' generator:
#'
#' * `legal_moves()` lists the legal moves.
#' * `in_check()` says whether the side to move is in check.
#' * `fen_after()` gives the FEN reached after playing `moves` from `fen`,
#'   which also checks that every move is legal.
#' * `side_to_move()` gives `"w"` or `"b"`.
#'
#' Each sets the engine's position to `fen` + `moves`.
#'
#' @inheritParams analyse_position
#' @param notation `"uci"` (the default) or `"san"`, for `legal_moves()`.
#' @return `legal_moves()`: a character vector (empty at checkmate or
#'   stalemate). `in_check()`: `TRUE` or `FALSE`. `fen_after()`: a FEN
#'   string. `side_to_move()`: `"w"` or `"b"`.
#' @export
#' @examplesIf !is.na(stockfish_path(required = FALSE))
#' legal_moves()                              # the 20 first moves
#' legal_moves(moves = "e4", notation = "san")
#' fools_mate <- c("f3", "e5", "g4", "Qh4#")
#' in_check(moves = fools_mate)               # TRUE
#' legal_moves(moves = fools_mate)            # none: it's mate
#' fen_after(c("e4", "c5"))
#' side_to_move(moves = c("e4", "c5"))        # "w"
legal_moves <- function(
  fen      = NULL,
  moves    = character(),
  notation = c("uci", "san"),
  engine   = sf_default()
) {
  notation <- match.arg(notation)
  engine$position(fen = fen, moves = moves)
  uci <- engine$legal_moves()
  if (notation == "uci" || !length(uci)) return(uci)
  uci_to_san(uci, fen = fen, moves = moves, sequence = FALSE, engine = engine)
}

#' @rdname legal_moves
#' @export
in_check <- function(fen = NULL, moves = character(), engine = sf_default()) {
  engine$position(fen = fen, moves = moves)
  engine$in_check()
}

#' @rdname legal_moves
#' @export
fen_after <- function(moves = character(), fen = NULL, engine = sf_default()) {
  engine$position(fen = fen, moves = moves)
  engine$fen
}

#' @rdname legal_moves
#' @export
side_to_move <- function(fen = NULL, moves = character(), engine = sf_default()) {
  engine$position(fen = fen, moves = moves)
  engine$stm
}
