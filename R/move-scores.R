# Scores for every legal move at every position of a game.
#
# analyse_game() compares each move with the engine's best move only. This
# scores *all* the moves available at each ply, so the move played can be
# placed within the full distribution of what the player could have done.
# plot_move_heatmap() (in move-heatmap.R) draws the result.

#' Score every legal move at each position of a game
#'
#' @description
#' For each ply, sets the position before the move and searches with
#' `MultiPV` high enough to cover every legal move, recording each move's
#' score and which one was played. The result is a tidy data frame with one
#' row per legal move per ply.
#'
#' Search limits (`depth`, `nodes`, `movetime`, ...) are passed to `$go()`.
#' Engine options (`multipv`, `threads`, `hash`, others in `...`) apply for
#' the run only and are restored afterwards, even on error; any not given
#' fall back to the session defaults from [sf_options()], then to the
#' engine's current value.
#'
#' @details
#' **Effort.** With MultiPV every root move is searched to the full depth,
#' so one position costs roughly (number of legal moves) times a
#' single-line search at the same depth. Lines are searched with their own
#' windows, so scores of poor moves are less refined than those near the
#' top. A modest depth (8-12) is usually plenty for a picture of the
#' distribution.
#'
#' **Scores** are from the mover's point of view (the player choosing the
#' move), so the comparison reads the same way for both colours.
#' `score_white` gives the same score from White's side. Mate scores are kept
#' as `score_type = "mate"` with the engine's \eqn{n} (moves to mate,
#' negative when being mated); [score_to_cp()] puts them on one scale.
#'
#' @inheritParams analyse_game
#' @param depth,nodes,movetime Search limits per position. Give at least
#'   one, e.g. `depth = 10`, here or in [sf_options()].
#' @param multipv Lines per search. The default, 256, is the engine's
#'   maximum and covers every legal move in any position. Lower values give
#'   only the top moves (with a warning for each position where moves were
#'   left out).
#' @return A data frame of class `sf_move_scores`, one row per legal move
#'   per ply, best move first within each ply:
#'
#'   | Column        | Meaning |
#'   |---------------|---------|
#'   | `ply`, `move_no`, `side` | the position: half-move number (from 1), full-move number, side to move |
#'   | `fen`         | FEN of the position before the move |
#'   | `n_legal`     | number of legal moves in the position |
#'   | `rank`        | the move's place in the engine's ordering (1 = best) |
#'   | `uci`, `san`  | the move |
#'   | `played`      | whether this is the move played in the game |
#'   | `score_type`, `score` | the move's score, mover's view |
#'   | `score_white` | the same score, White's view |
#'   | `depth`, `seldepth`, `nodes` | of the search as a whole |
#'
#'   Attributes: `headers` (PGN tags), `start_fen`, `engine` (name),
#'   `limits` (search limits) and `options` (engine options given).
#' @seealso [plot_move_heatmap()] to draw it; [analyse_game()] for a
#'   best-move-only review.
#' @export
#' @examples
#' if (!is.na(stockfish_path(required = FALSE))) {
#'   ms <- analyse_move_scores(c("e4", "e5", "Nf3"), depth = 6)
#'   head(ms)
#'   ms[ms$played, c("ply", "san", "rank", "n_legal", "score")]
#' }
analyse_move_scores <- function(
  game,
  depth    = NULL,
  nodes    = NULL,
  movetime = NULL,
  multipv  = 256,
  threads  = NULL,
  hash     = NULL,
  ...,
  fen      = NULL,
  progress = getOption("stockfishR.progress", TRUE),
  engine   = sf_default()
) {
  args   <- engine_args(engine, ...)   # includes MultiPV = multipv
  game   <- as_game(game, fen = fen, engine = engine)
  limits <- args$limits
  if (!any(names(limits) %in% budget_limits)) {
    sf_abort(
      "Give at least one search limit, e.g. `depth = 10`.",
      class = "stockfishR_bad_argument"
    )
  }
  n <- length(game$uci)

  local_engine_options(engine, args$options)
  engine$new_game()

  out <- vector("list", n)
  bar <- batch_progress(n, "plies", progress)
  for (k in seq_len(n)) {
    engine$position(fen = game$fen, moves = game$uci[seq_len(k - 1L)])
    fen_k   <- engine$fen
    stm     <- engine$stm
    n_legal <- length(engine$legal_moves())
    res     <- do.call(engine$go, limits)
    f       <- res$final

    if (nrow(f) < n_legal) {
      warning(
        sprintf("Ply %d: %d of %d legal moves scored; raise `multipv`.", k, nrow(f), n_legal),
        call. = FALSE
      )
    }

    out[[k]] <- data.frame(
      ply              = k,
      move_no          = fen_move_numbers(game$fen, k)[k],
      side             = stm,
      fen              = fen_k,
      n_legal          = n_legal,
      rank             = f$multipv,
      uci              = f$move,
      san              = f$san,
      played           = f$move == game$uci[k],
      score_type       = f$score_type,
      score            = f$score,
      score_white      = f$score_white,
      # info `nodes` is a running total, so the search's is the largest
      depth            = max(f$depth),
      seldepth         = max(f$seldepth),
      nodes            = max(f$nodes),
      stringsAsFactors = FALSE
    )
    if (!is.null(bar)) cli::cli_progress_update(id = bar)
  }

  res <- do.call(rbind, out)
  if (is.null(res)) res <- empty_move_scores()
  rownames(res) <- NULL
  structure(
    res,
    headers   = game$headers,
    start_fen = game$fen,
    engine    = engine$id,
    limits    = limits,
    options   = args$options,
    class     = c("sf_move_scores", "data.frame")
  )
}

#' @export
print.sf_move_scores <- function(x, n = 10, ...) {
  plies <- length(unique(x$ply))
  cat(
    "<sf_move_scores> ", nrow(x), " moves scored over ", plies, " plies",
    if (!is.null(attr(x, "engine"))) paste0(" by ", attr(x, "engine")),
    "\n",
    sep = ""
  )
  cols <- intersect(
    c("ply", "move_no", "side", "rank", "san", "played", "score_type", "score", "n_legal"),
    names(x)
  )
  print(utils::head(as.data.frame(unclass(x), stringsAsFactors = FALSE)[cols], n), row.names = FALSE)
  if (nrow(x) > n) cat("# ... ", nrow(x) - n, " more rows\n", sep = "")
  invisible(x)
}

#' @export
plot.sf_move_scores <- function(x, ...) {
  print(plot_move_heatmap(x, ...))
  invisible(x)
}

# Zero-row result with the right column types, for a game with no moves.
empty_move_scores <- function() {
  data.frame(
    ply              = integer(),
    move_no          = integer(),
    side             = character(),
    fen              = character(),
    n_legal          = integer(),
    rank             = integer(),
    uci              = character(),
    san              = character(),
    played           = logical(),
    score_type       = character(),
    score            = numeric(),
    score_white      = numeric(),
    depth            = integer(),
    seldepth         = integer(),
    nodes            = numeric(),
    stringsAsFactors = FALSE
  )
}
