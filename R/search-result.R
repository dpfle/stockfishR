# The result of one search: the `sf_search` object returned by
# Stockfish$go(). A plain S3 list, so it's easy to pull apart with `$`.

#' Search results
#'
#' @description
#' `Stockfish$go()`, `$analyse()` and `$compare_moves()` return an object of
#' class `sf_search`, a list with:
#'
#' * `bestmove` -- the engine's chosen move, in UCI (`"(none)"` at
#'   checkmate or stalemate).
#' * `ponder` -- the reply the engine expects, or `NA`.
#' * `final` -- data frame with one row per principal variation (one row
#'   unless `MultiPV` > 1), best first: the engine's final report.
#' * `info` -- data frame with every scored `info` line printed during the
#'   search, in order. Useful for looking at how the evaluation evolved with
#'   depth.
#'
#' Both data frames share these columns: `depth`, `seldepth`, `multipv`,
#' `score_type` (`"cp"` or `"mate"`), `score` (centipawns or moves to mate,
#' side to move's view), `bound` (`"lower"`/`"upper"` when the score is only
#' a bound, else `NA`), `win`/`draw`/`loss` (the engine's own
#' win/draw/loss probabilities, 0 to 1, side to move's view; see "Win, draw
#' and loss" below), `nodes`, `nps`, `hashfull`, `tbhits`, `time_ms`, `pv`
#' (space-separated UCI moves), `stm` and `score_white` (score from White's
#' view).
#'
#' `final` adds `move` (the first move of the line, UCI), `san` (the same
#' move in SAN), and `score_gap` (centipawns relative to the best line: 0
#' for the best, negative for worse; `NA` when either score is a mate).
#' After `$compare_moves()` it also has `requested`.
#'
#' `as.data.frame()` returns `final`. Printing shows a compact summary,
#' without `win`/`draw`/`loss`; [wdl()] extracts those.
#'
#' @section Win, draw and loss:
#' `win`, `draw` and `loss` are Stockfish's own estimate of the game's
#' outcome from the position, as it reports them with the UCI option
#' `UCI_ShowWDL` (printed per mille; divided by 1000 here). stockfishR
#' turns that option on when the engine starts, so they are filled in by
#' default; `uci_showwdl = FALSE` turns them off. stockfishR never computes
#' them itself: they are `NA` when the engine doesn't report them (engines
#' older than Stockfish 12, or other engines without the option). The one
#' exception is a position that is already over, where the engine searches
#' nothing and reports no probabilities: checkmate is filled in as a loss
#' for the side to move, and stalemate as a draw, since those are the
#' result rather than an estimate.
#'
#' They are the engine's model, not a property of the position. Stockfish
#' fits it to its own self-play games, so they are the chances of
#' *Stockfish against itself* (at a fixed time control) reaching each
#' result, not of two humans. Since Stockfish 15.1 the evaluation is scaled
#' so that +1.00 means a 50% chance of winning in this model, and from
#' Stockfish 16 the model also takes the material on the board into
#' account, so the same evaluation can give different probabilities in
#' different positions, and in different Stockfish versions.
#'
#' @param x An `sf_search` object.
#' @param ... Ignored.
#' @examplesIf !is.na(stockfish_path(required = FALSE))
#' sf     <- Stockfish$new(depth = 12, multipv = 3)
#' search <- sf$analyse(moves = c("e4", "e5", "Nf3"))
#' search                         # compact summary of the three lines
#' search$bestmove
#' search$final[, c("multipv", "san", "score", "score_gap", "depth")]
#' wdl(search)                    # the engine's own win/draw/loss
#'
#' # How the best line's score changed with depth
#' best <- search$info[search$info$multipv == 1, ]
#' best[, c("depth", "score", "nodes")]
#'
#' sf$quit()
#' @name sf_search
NULL

# Build an sf_search from the engine's final `bestmove` line and the parsed
# info lines (with `stm` and `score_white` already added).
new_sf_search <- function(bestmove_line, info) {
  bm    <- strsplit(bestmove_line, " ", fixed = TRUE)[[1]]
  final <- final_lines(info)

  # Each candidate's first move, and its score relative to the best line
  final$move      <- sub(" .*$", "", final$pv)
  cp              <- ifelse(final$score_type == "cp", final$score, NA)
  final$score_gap <- if (nrow(final)) cp - cp[1] else numeric()

  structure(
    list(
      bestmove = bm[2],
      ponder   = if (length(bm) >= 4) bm[4] else NA_character_,
      final    = final,
      info     = info
    ),
    class = "sf_search"
  )
}

# Final line per principal variation: the last line for each `multipv`
# index. Together these are the engine's final report, listing every
# candidate once.
#
# A line cut off mid-search keeps its `bound` ("lower"/"upper"): its score
# is a limit rather than exact. Earlier lines are never substituted, since
# candidates are reordered between iterations and an older line for the
# same `multipv` index can be a different move.
final_lines <- function(info) {
  f <- info[!duplicated(info$multipv, fromLast = TRUE), , drop = FALSE]
  f <- f[order(f$multipv), , drop = FALSE]
  rownames(f) <- NULL
  f
}

#' @rdname sf_search
#' @export
print.sf_search <- function(x, ...) {
  # Printed in three parts so long lines don't wrap the score table:
  #   1. each candidate's line of play (`multipv`, `pv`)
  #   2. the best move and expected reply
  #   3. the scores, with each candidate's first move and its score gap
  f <- x$final

  if (nrow(f)) {
    print_pv_table(f$multipv, f$pv)
    cat("\n")
  }

  cat(
    "bestmove ", x$bestmove,
    if (!is.na(x$ponder)) paste0("  (ponder ", x$ponder, ")"),
    "\n",
    sep = ""
  )

  if (nrow(f)) {
    f$Knps <- sprintf("%.1f", f$nps / 1000)   # thousands of nodes per second
    cols <- intersect(
      c(
        "multipv", "san", "move", "requested", "depth", "score_type", "score",
        "bound", "score_gap", "score_white",
        "nodes", "Knps"
      ),
      names(f)
    )
    # Hide columns that carry no information (e.g. score_gap at a mate).
    # win/draw/loss are left out to keep the table narrow; they're in
    # `$final`.
    cols <- cols[vapply(f[cols], function(v) !all(is.na(v)), TRUE)]
    print(f[cols], row.names = FALSE)
  }
  invisible(x)
}

#' @rdname sf_search
#' @param row.names,optional Ignored; present for compatibility with the
#'   [as.data.frame()] generic.
#' @export
as.data.frame.sf_search <- function(x, row.names = NULL, optional = FALSE, ...) {
  x$final
}

# Two-column table of lines of play. Written by hand rather than with
# print.data.frame(), which moves a too-wide `pv` column into a separate
# block; here long lines wrap within their own column instead.
print_pv_table <- function(multipv, pv) {
  w      <- max(nchar("multipv"), nchar(multipv))
  indent <- strrep(" ", w + 2)
  width  <- max(getOption("width") - w - 2, 20)
  cat(formatC("multipv", width = w), "  pv\n", sep = "")
  for (i in seq_along(pv)) {
    lines <- if (is.na(pv[i])) "" else strwrap(pv[i], width = width)
    cat(formatC(multipv[i], width = w), "  ", lines[1], "\n", sep = "")
    for (l in lines[-1]) cat(indent, l, "\n", sep = "")
  }
}

# In a position that is already over, Stockfish searches nothing and prints
# `info depth 0 score mate 0` (checkmate) or `score cp 0` (stalemate) with
# no `wdl`, even with UCI_ShowWDL on. The result is then known rather than
# estimated, so fill it in: a loss for the side to move, or a draw. Only
# when the engine would otherwise report WDL, so turning UCI_ShowWDL off
# still gives NA throughout.
fill_game_over_wdl <- function(res, engine) {
  over <- identical(res$bestmove, "(none)") && nrow(res$final) == 1L
  if (!over || !isTRUE(wdl_enabled(engine))) return(res)
  wdl <- if (identical(res$final$score_type, "mate")) c(0, 0, 1) else c(0, 1, 0)
  for (part in c("final", "info")) {
    res[[part]]$win  <- rep(wdl[1], nrow(res[[part]]))
    res[[part]]$draw <- rep(wdl[2], nrow(res[[part]]))
    res[[part]]$loss <- rep(wdl[3], nrow(res[[part]]))
  }
  res
}

# Whether the engine reports win/draw/loss: it has UCI_ShowWDL and it's on.
wdl_enabled <- function(engine) {
  "UCI_ShowWDL" %in% engine$options$name && isTRUE(engine$get_option("UCI_ShowWDL"))
}
