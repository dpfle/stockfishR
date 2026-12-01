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
#' a bound, else `NA`), `wdl_w`/`wdl_d`/`wdl_l` (per mille; only with
#' `UCI_ShowWDL = TRUE`), `nodes`, `nps`, `hashfull`, `tbhits`, `time_ms`,
#' `pv` (space-separated UCI moves), `stm` and `score_white` (score from
#' White's view).
#'
#' `final` adds `move` (the first move of the line, UCI), `san` (the same
#' move in SAN), and `score_gap` (centipawns relative to the best line: 0
#' for the best, negative for worse; `NA` when either score is a mate).
#' After `$compare_moves()` it also has `requested`.
#'
#' `as.data.frame()` returns `final`.
#'
#' @param x An `sf_search` object.
#' @param ... Ignored.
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
        "bound", "score_gap", "score_white", "wdl_w", "wdl_d", "wdl_l",
        "nodes", "Knps"
      ),
      names(f)
    )
    # Hide columns that carry no information (e.g. wdl_* without UCI_ShowWDL)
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
