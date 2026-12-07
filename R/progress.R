# Progress bars for long searches and batch analyses.
#
# A search reports nothing until it ends, so a deep search looks the same as
# a hung one. Stockfish does stream `info` lines while it searches, though,
# and those say how far it has got: the depth reached, the nodes searched,
# the current best line and its score. The bar is built from them.
#
# The cost is kept negligible:
# * Nothing is drawn unless the session is interactive and the search has
#   already run for a while (cli's `cli.progress_show_after`, 2 seconds by
#   default), so quick searches never show a bar.
# * Each batch of engine output is scanned once for its last scored line,
#   which is parsed on its own; nothing else is parsed until the search ends.
# * cli throttles redraws (several per second at most).
# * The engine's search is untouched: it prints these lines anyway.

#' Progress bars
#'
#' @description
#' Long searches and batch analyses show a progress bar (from the cli
#' package) in interactive sessions, so a deep search can be told apart from
#' a hung one.
#'
#' * A single search ([analyse()], [best_move()], `$go()` and the rest) fills
#'   the bar in the units of its limit: depth reached out of `depth` (as
#'   Lichess shows it), nodes searched out of `nodes`, or time out of
#'   `movetime`. With several limits the bar follows whichever is closest to
#'   done, since that one ends the search. Alongside it are the elapsed time
#'   and the live depth, evaluation (White's point of view) and best move.
#'   A search limited only by `mate` has no end point to measure, so it
#'   shows a spinner instead of a bar.
#' * [analyse_game()] and [rank_moves()] show one bar for the whole
#'   game (positions done out of total, with an estimate of the time left)
#'   instead of one per search.
#'
#' Depth is not linear in time: each extra ply takes longer than the last,
#' so a depth bar slows down as it fills. A `nodes` or `movetime` bar fills
#' at a roughly steady rate.
#'
#' The live best move is shown in SAN without the check mark (`+`), which
#' would need the engine, and the engine is busy searching.
#'
#' Bars appear only after the work has run for a couple of seconds (cli's
#' `cli.progress_show_after` option, 2 seconds by default), are redrawn a
#' few times a second at most, and are removed when the work is done. They
#' cost a negligible amount: the engine prints its progress lines whether
#' or not anything reads them.
#'
#' @section Turning them off:
#' Every searching function takes a `progress` argument: `progress = FALSE`
#' turns the bar off for that call. Its default is the `stockfishR.progress`
#' option, so `options(stockfishR.progress = FALSE)` turns bars off for the
#' session (for example in an `.Rprofile`), and `progress = TRUE` still
#' shows one for a single call. For [analyse_game()] and
#' [rank_moves()], `progress = FALSE` also hides the bars of the
#' searches inside them. Bars never show in non-interactive sessions
#' (`Rscript`, knitr, tests).
#'
#' This is a display setting, not an engine option, so it is not set with
#' `$set_option()` or [sf_options()]; those are for the engine's own
#' settings.
#'
#' @examples
#' # No bars for the rest of the session ...
#' old <- options(stockfishR.progress = FALSE)
#' # ... and back to how it was
#' options(old)
#'
#' @examplesIf !is.na(stockfish_path(required = FALSE))
#' # One search without a bar, whatever the option says
#' analyse(moves = "e4", depth = 12, progress = FALSE)
#'
#' @name stockfishR-progress
NULL

# Whether to show a bar: the call asks for one (its `progress` argument,
# which defaults to the stockfishR.progress option), the session is
# interactive, and no batch is running (an inner search bar would fight the
# batch's bar for the line, and a batch run with progress = FALSE wants
# none at all).
#
# @param progress The calling function's `progress` argument.
show_progress <- function(progress) {
  isTRUE(progress) && is_interactive() && !isTRUE(the$batch_progress)
}

# interactive(), as a package function so tests can pretend.
is_interactive <- function() interactive()

# ---- Single searches -----------------------------------------------------

# Limits that have an end point the bar can fill towards.
progress_units <- c("depth", "nodes", "movetime")

# Start a progress bar for one search, and return the function that feeds
# it. The bar belongs to `envir` (the caller's frame): cli removes it when
# that function returns, however it returns (an error or interrupt
# included).
#
# @param limits Named search limits, as sent with `go`.
# @param fen    FEN of the position searched.
# @param legal  Its legal moves, in UCI, for the SAN of the live best move.
# @param envir  Frame that owns the bar.
# @return A function taking the lines read since its last call (possibly
#   none), which updates the bar.
search_progress <- function(limits, fen, legal, envir = parent.frame()) {
  # Now, not lazily: `legal` comes from the engine, which mustn't be asked
  # anything once the search has started
  force(legal)
  units <- intersect(progress_units, names(limits))
  board <- fen_board(fen)
  stm   <- fen_field(fen, 2)
  t0    <- Sys.time()

  # Running state, updated as lines arrive
  st <- list(depth = NA_real_, nodes = NA_real_, eval = "", san = "", pv = "")

  # SAN of the root moves, cached: the best move rarely changes, and each
  # conversion is a few vector operations on the board
  san_of <- function(m) {
    if (!nzchar(m) || !m %in% legal) return(m)
    if (!identical(m, st$pv)) {
      st$pv  <<- m
      st$san <<- san_core(m, legal, board)
    }
    st$san
  }

  if (length(units)) {
    # auto_terminate = FALSE: the bar can reach 100% before `bestmove`
    # arrives (movetime elapsed, or the last depth reported), and cli would
    # otherwise close it there, so the next update would fail. The bar
    # closes when `envir`'s function returns instead.
    id <- cli::cli_progress_bar(
      total          = 100,
      auto_terminate = FALSE,
      format = paste(
        "{cli::pb_spin} {cli::pb_extra$limit} {cli::pb_bar} {cli::pb_percent}",
        "| {cli::pb_extra$live} | {cli::pb_elapsed}"
      ),
      extra  = list(limit = "Searching", live = ""),
      .envir = envir
    )
  } else {
    id <- cli::cli_progress_bar(
      total  = NA,
      format = paste(
        "{cli::pb_spin} {cli::pb_extra$limit}",
        "| {cli::pb_extra$live} | {cli::pb_elapsed}"
      ),
      extra  = list(limit = search_label(limits), live = ""),
      .envir = envir
    )
  }

  function(lines = character()) {
    if (length(lines)) {
      latest <- latest_info(lines)
      if (!is.null(latest)) {
        if (!is.na(latest$depth)) st$depth <<- latest$depth
        if (!is.na(latest$nodes)) st$nodes <<- latest$nodes
        if (!is.na(latest$score)) st$eval <<- format_live_eval(latest, stm)
        if (!is.na(latest$pv)) san_of(sub(" .*$", "", latest$pv))
      }
    }
    elapsed_ms <- as.numeric(difftime(Sys.time(), t0, units = "secs")) * 1000
    p          <- progress_fraction(limits, st$depth, st$nodes, elapsed_ms)
    live       <- trimws(paste(
      if (!identical(p$unit, "depth") && !is.na(st$depth)) paste("depth", st$depth),
      st$eval,
      st$san
    ))
    if (length(units)) {
      cli::cli_progress_update(
        set    = floor(100 * p$fraction),
        extra  = list(limit = p$label, live = live),
        id     = id,
        .envir = envir
      )
    } else {
      cli::cli_progress_update(
        extra  = list(limit = search_label(limits), live = live),
        id     = id,
        .envir = envir
      )
    }
    invisible(NULL)
  }
}

# How far a search has got towards its limits: the fraction done (0 to 1),
# the limit it was measured against, and a label in that limit's units,
# e.g. "depth 18/30", "nodes 1.2M/5M", "time 3.1s/10s". With several
# limits, the one closest to done ends the search, so that one is shown.
# A pure function of the counters, so it's tested without an engine.
#
# @param limits     Named search limits.
# @param depth      Depth reached so far (NA before the first info line).
# @param nodes      Nodes searched so far (NA likewise).
# @param elapsed_ms Time since the search started, in milliseconds.
# @return list(fraction, unit, label); unit is NA when no limit has an end
#   point (a mate-only search).
progress_fraction <- function(limits, depth, nodes, elapsed_ms) {
  done <- c(
    depth    = if (is.null(limits$depth)) NA else depth / limits$depth,
    nodes    = if (is.null(limits$nodes)) NA else nodes / limits$nodes,
    movetime = if (is.null(limits$movetime)) NA else elapsed_ms / limits$movetime
  )
  given <- done[intersect(progress_units, names(limits))]
  if (!length(given)) {
    return(list(fraction = NA_real_, unit = NA_character_, label = search_label(limits)))
  }
  given[is.na(given)] <- 0                 # no info line yet
  unit <- names(given)[which.max(given)]   # first wins a tie, depth first
  frac <- min(max(given[[unit]], 0), 1)

  label <- switch(
    unit,
    depth    = sprintf("depth %s/%s", if (is.na(depth)) 0 else depth, limits$depth),
    nodes    = sprintf(
      "nodes %s/%s",
      format_count(if (is.na(nodes)) 0 else nodes),
      format_count(limits$nodes)
    ),
    movetime = sprintf(
      "time %s/%s",
      format_secs(min(elapsed_ms, limits$movetime)),
      format_secs(limits$movetime)
    )
  )
  list(fraction = frac, unit = unit, label = label)
}

# What a search without an end point is doing, e.g. "Searching for mate in 5".
search_label <- function(limits) {
  if (!is.null(limits$mate)) paste("Searching for mate in", limits$mate) else "Searching"
}

# The last scored info line of the best line (multipv 1) in a batch of
# output, parsed; or, if there is none, the last line reporting nodes, for
# the node count alone. NULL if the batch has neither.
#
# Only one line per batch is parsed: grep() over the batch is cheap, and
# the full parse of every line waits until the search is over.
latest_info <- function(lines) {
  scored <- grep("^info .*\\bscore\\b", lines, value = TRUE)
  scored <- scored[!grepl("\\bmultipv ([2-9]|[1-9][0-9]+)\\b", scored)]
  if (length(scored)) return(parse_info_line(scored[length(scored)]))
  counted <- grep("^info .*\\bnodes\\b", lines, value = TRUE)
  if (length(counted)) return(parse_info_line(counted[length(counted)]))
  NULL
}

# Evaluation for the bar, from White's point of view as Lichess shows it:
# "+0.35", "-1.20", "#3" (White mates in 3), "#-3" (Black mates in 3).
#
# @param info One parsed info line (score is the side to move's view).
# @param stm  Side to move, "w" or "b".
format_live_eval <- function(info, stm) {
  s <- info$score * if (stm == "w") 1 else -1
  if (identical(info$score_type, "mate")) {
    paste0("#", s)
  } else {
    sprintf("%+.2f", s / 100)
  }
}

# Short counts for labels: 950, 12K, 1.2M, 3.4G.
format_count <- function(x) {
  units <- c(1e9, 1e6, 1e3)
  sfx   <- c("G", "M", "K")
  for (i in seq_along(units)) {
    if (x >= units[i]) {
      v <- x / units[i]
      return(paste0(if (v < 10) sprintf("%.1f", v) else sprintf("%.0f", v), sfx[i]))
    }
  }
  sprintf("%.0f", x)
}

# Milliseconds as seconds for labels: "0.5s", "12s", "2m05s".
format_secs <- function(ms) {
  s <- ms / 1000
  if (s < 10) return(sub("\\.0s$", "s", sprintf("%.1fs", s)))
  if (s < 60) return(sprintf("%.0fs", s))
  sprintf("%dm%02ds", as.integer(s %/% 60), as.integer(round(s %% 60)))
}

# ---- Batches -------------------------------------------------------------

# Start a bar over the positions of a game, owned by `envir`, and mark a
# batch as running so the searches inside it don't draw their own bars
# (whether or not the batch shows one). Both are undone when `envir`'s
# function returns, however it returns.
#
# @param n        Number of searches.
# @param what     What is counted, e.g. "positions".
# @param progress The calling function's `progress` argument.
# @param envir    Frame that owns the bar.
# @return The bar's id, for cli::cli_progress_update(), or NULL when no bar
#   is shown.
batch_progress <- function(n, what, progress, envir = parent.frame()) {
  show <- show_progress(progress)   # before the flag below is set
  old  <- the$batch_progress
  the$batch_progress <- TRUE
  do.call(
    base::on.exit,
    list(substitute(the$batch_progress <- old, list(old = old)), add = TRUE),
    envir = envir
  )
  if (!show) return(NULL)
  cli::cli_progress_bar(
    total  = n,
    format = paste(
      "{cli::pb_spin} Analysing {cli::pb_bar} {cli::pb_current}/{cli::pb_total}",
      what,
      "| {cli::pb_elapsed} | ETA {cli::pb_eta}"
    ),
    .envir = envir
  )
}
