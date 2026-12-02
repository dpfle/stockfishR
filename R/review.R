# Game review: evaluate every position of a game and score each move.
#
# Win% and move accuracy follow Lichess's published formulas
# (https://lichess.org/page/accuracy). Move classes use Chess.com's
# published expected-points thresholds, with expected points taken as
# Win% / 100.
#
# The pure scoring functions (win_pct(), move_accuracy(), classify_move(),
# game_accuracy()) need no engine and are tested directly. analyse_game()
# is the only part that searches.

# ---- Win%, accuracy, classes ---------------------------------------------

#' Win probability, move accuracy and move classes
#'
#' @description
#' The building blocks of a game review, usable on their own:
#'
#' * `win_pct()` turns an evaluation into White's winning chances, in
#'   percent, with Lichess's logistic model:
#'   \deqn{W = 50 + 50 \left(\frac{2}{1 + e^{-0.00368208\,c}} - 1\right),}
#'   where \eqn{c} is the evaluation in centipawns clipped to
#'   \eqn{[-1000, 1000]}. A forced mate counts as \eqn{\pm 1000} (Win% 97.5
#'   or 2.5); a position that is already checkmate is 100 or 0.
#' * `move_accuracy()` is Lichess's per-move accuracy from the mover's Win%
#'   before and after the move:
#'   \deqn{A = 103.1668 \, e^{-0.04354 (W_\mathrm{before} - W_\mathrm{after})} - 3.1669 + 1,}
#'   clamped to \eqn{[0, 100]}, and 100 when the move doesn't lose ground.
#' * `classify_move()` labels moves by expected points lost (Win% lost /
#'   100) with Chess.com's thresholds: `best` (the engine's choice),
#'   `excellent` (< 0.02), `good` (< 0.05), `inaccuracy` (< 0.10),
#'   `mistake` (< 0.20), else `blunder`.
#' * `score_to_cp()` puts centipawn and mate scores on one scale, for
#'   ranking: mate in \eqn{n} becomes \eqn{\pm(\mathtt{mate\_cp} - n)}, so
#'   every mate outranks every centipawn score and faster mates outrank
#'   slower ones.
#'
#' All are vectorised.
#'
#' @param cp Evaluation in centipawns from White's point of view (`NA` where
#'   the score is a mate).
#' @param mate Signed moves to mate from White's point of view, or `NA`.
#'   Positive means White mates; `0` means the position is already mate.
#' @param mated_side Where `mate == 0`, the side that has been mated (`"w"`
#'   or `"b"`), i.e. the side to move.
#' @return `win_pct()`: White's Win%, 0 to 100. `move_accuracy()`: accuracy
#'   in percent. `classify_move()`: a character vector of classes.
#'   `score_to_cp()`: numeric scores.
#' @references Lichess, "Accuracy", <https://lichess.org/page/accuracy>.
#'   Chess.com, "How are moves classified?",
#'   <https://support.chess.com/en/articles/8572705>.
#' @export
#' @examples
#' win_pct(c(-300, 0, 150, 2000))
#' win_pct(NA, mate = 3)                     # White mates in 3
#' win_pct(NA, mate = 0, mated_side = "b")   # Black is checkmated
#'
#' move_accuracy(before = 60, after = c(60, 55, 40))
#' classify_move(c(0, 0.01, 0.07, 0.3), is_best = c(TRUE, FALSE, FALSE, FALSE))
#' score_to_cp(c(35, 2, -4), c("cp", "mate", "mate"))
win_pct <- function(cp, mate = NA, mated_side = NA) {
  n          <- max(length(cp), length(mate), length(mated_side))
  cp         <- rep_len(cp, n)
  mate       <- rep_len(mate, n)
  mated_side <- rep_len(mated_side, n)

  # A mate counts as the clipping bound, signed by who mates
  cp_eff <- ifelse(is.na(mate), pmin(pmax(cp, -1000), 1000), sign(mate) * 1000)
  wp     <- 50 + 50 * (2 / (1 + exp(-0.00368208 * cp_eff)) - 1)

  # Mate on the board: the side to move has lost
  over <- !is.na(mate) & mate == 0
  wp[over] <- ifelse(mated_side[over] == "w", 0, 100)
  wp
}

#' @rdname win_pct
#' @param before,after The mover's Win% before and after the move.
#' @export
move_accuracy <- function(before, after) {
  acc <- 103.1668100711649 * exp(-0.04354415386753951 * (before - after)) -
    3.166924740191411 +
    1   # Lichess's "uncertainty bonus"
  pmin(pmax(ifelse(after >= before, 100, acc), 0), 100)
}

#' @rdname win_pct
#' @param ep_loss Expected points lost, Win% lost / 100.
#' @param is_best Whether each move was the engine's top choice.
#' @export
classify_move <- function(ep_loss, is_best = FALSE) {
  cls <- as.character(cut(
    ep_loss,
    breaks = c(-Inf, 0.02, 0.05, 0.10, 0.20, Inf),
    labels = c("excellent", "good", "inaccuracy", "mistake", "blunder"),
    right  = FALSE
  ))
  # ifelse() takes its length from the condition, so recycle is_best first
  ifelse(rep_len(as.logical(is_best), length(cls)), "best", cls)
}

#' @rdname win_pct
#' @param score,score_type Engine scores and their types (`"cp"` or
#'   `"mate"`), as in an [sf_search] table.
#' @param mate_cp The value a mate in 0 maps to.
#' @export
score_to_cp <- function(score, score_type, mate_cp = 10000) {
  ifelse(score_type == "mate", sign(score) * (mate_cp - abs(score)), score)
}

# The six move classes, best first. Used for factor levels and counts.
move_classes <- c("best", "excellent", "good", "inaccuracy", "mistake", "blunder")

# ---- Analysis ------------------------------------------------------------

#' Review a game: evaluate every position and score every move
#'
#' @description
#' Searches the starting position and the position after each move (so
#' \eqn{n + 1} searches for \eqn{n} moves), then scores each move by how
#' much it changed the mover's winning chances.
#'
#' A move counts as no loss when it is the engine's own choice in the
#' position before it, or when it delivers mate. (Two independent searches
#' can disagree by a few centipawns; this keeps the engine's move from being
#' marked down against itself.)
#'
#' By default the positions are searched backward, from the last to the
#' first; see "Backward or forward" below. The result is in game order
#' either way.
#'
#' `analyse_pgn()` is another name for the same function.
#'
#' @param game The game: a PGN file path or PGN text (read with
#'   [read_pgn_moves()]), the list that function returns, or a character
#'   vector of moves, one per element, in SAN (e.g. `c("e4", "e5", "Nf3")`)
#'   or UCI (e.g. `c("e2e4", "e7e5")`), mixed if you like.
#' @inheritParams analyse_position
#' @param depth,nodes,movetime Search limits per position. With none given
#'   here or as the engine's default (see [sf_options()]), `r fallback_doc("review")`, the same for
#'   every move.
#' @param threads,hash,... Engine options for this run, and any other search
#'   limits or engine options in `...`, as for [analyse()]. Options are set
#'   once, before the first position, and restored afterwards.
#' @param fen Starting FEN. Defaults to the game's own `FEN` tag if it has
#'   one, else the standard starting position.
#' @param direction Order the positions are searched in: `"backward"` (the
#'   default; last position first) or `"forward"` (game order). See
#'   "Backward or forward" below for which suits what.
#' @param progress Whether to show a progress bar over the game's
#'   positions. Defaults to the `stockfishR.progress` option (`TRUE` if
#'   unset). Bars only appear in interactive sessions, once the work has run
#'   for a couple of seconds; see [stockfishR-progress].
#' @section Backward or forward:
#' The engine keeps a hash table of positions it has searched, and
#' `analyse_game()` keeps it from one search to the next (it is cleared
#' once, before the first). So the order the positions are searched in
#' matters: each search starts out knowing what the earlier ones found.
#'
#' * **Backward** (the default), from the final position to the start, is
#'   known as *backward analysis* (ChessBase and Arena, among others, use
#'   the term). It is the better choice for **reviewing one game**. The
#'   searches of later positions are already in the hash when the earlier
#'   ones run, so a tactic a few moves ahead is seen sooner, there are
#'   fewer horizon errors, and the loss is pinned on the move that caused
#'   it rather than a move or two later.
#' * **Forward**, in game order, is the better choice for **statistics
#'   across games** (average loss, accuracy by rating, and so on). Going
#'   backward, the line actually played is in effect searched deeper than
#'   the alternatives, so how precise an evaluation is depends on which
#'   move was played, and the same position can get a different evaluation
#'   in different games. Forward searches have more even precision.
#'
#' Both are reproducible run to run with `threads = 1` and a `nodes` or
#' `depth` limit. The two directions can give slightly different
#' evaluations, since each search sees a different hash. The result is in
#' game order either way, and `attr(review, "direction")` records which was
#' used.
#'
#' @return A data frame of class `sf_review`, one row per move (ply):
#'
#'   | Column      | Meaning |
#'   |-------------|---------|
#'   | `ply`       | half-move number, from 1 |
#'   | `move_no`   | full-move number, as in PGN |
#'   | `side`      | the mover, `"w"` or `"b"` |
#'   | `san`, `uci`| the move played |
#'   | `best_uci`, `best_san` | the engine's choice in the position before the move |
#'   | `eval`      | evaluation after the move, in pawns, White's view (`NA` for a mate) |
#'   | `mate`      | moves to mate after the move, White's view (`NA` if none) |
#'   | `white_win`, `draw`, `black_win` | the engine's own probabilities of each result after the move, 0 to 1 (`NA` if the engine doesn't report them; see "Win, draw and loss" in [sf_search]) |
#'   | `wp_before`, `wp_after` | White's Win% before and after the move, from Lichess's model (see [win_pct()]) |
#'   | `wp_loss`   | Win% points the mover lost (0 for the engine's move) |
#'   | `cp_loss`   | centipawns the mover lost, evaluations clipped to +/-1000 with mates as +/-1000 (for ACPL) |
#'   | `accuracy`  | the move's accuracy, see [move_accuracy()] |
#'   | `class`     | see [classify_move()] |
#'
#'   Attributes: `headers` (the PGN tags), `start_eval` (`cp`, `mate`,
#'   `white_win`, `draw` and `black_win` of the starting position), `fen` (the starting FEN or `NULL`), `engine`
#'   (the name the engine reports, e.g. `"Stockfish 17.1"`), `limits` (the
#'   search limits), `options` (the engine options given), `nodes` (the
#'   nodes searched in each position, the start first, in game order) and
#'   `direction`.
#'
#'   Printing shows a move table and each side's accuracy;
#'   [summary()][summary.sf_review] gives per-side figures, and
#'   [plot()][plot.sf_review] the evaluation graph.
#' @seealso [game_accuracy()], [move_table()], [plot()][plot.sf_review].
#' @export
#' @examples
#' if (!is.na(stockfish_path(required = FALSE))) {
#'   pgn <- system.file("extdata", "opera-game.pgn", package = "stockfishR")
#'   rv  <- analyse_game(pgn, depth = 10)
#'   rv
#'   summary(rv)
#' }
analyse_game <- function(
  game,
  depth     = NULL,
  nodes     = NULL,
  movetime  = NULL,
  threads   = NULL,
  hash      = NULL,
  ...,
  fen       = NULL,
  direction = c("backward", "forward"),
  progress  = getOption("stockfishR.progress", TRUE),
  engine    = sf_default()
) {
  direction <- match.arg(direction)
  args      <- engine_args(engine, ...)
  game   <- as_game(game, fen = fen, engine = engine)
  fen    <- game$fen
  limits <- args$limits
  limits <- use_fallback_limit(limits, "review", "analyse_game")

  uci <- game$uci
  n   <- length(uci)

  # One search per position: the start (k = 0), then after each move
  pos <- data.frame(
    cp               = rep(NA_real_, n + 1),
    mate             = NA_real_,
    best             = NA_character_,
    best_san         = NA_character_,
    stm              = NA_character_,
    win              = NA_real_,      # the engine's own WDL, side to move's view
    draw             = NA_real_,
    loss             = NA_real_,
    nodes            = NA_real_,
    stringsAsFactors = FALSE
  )
  local_engine_options(engine, args$options)
  engine$new_game()
  bar <- batch_progress(n + 1, "positions", progress)
  # One search per position, k plies into the game. Backward by default, so
  # the hash built on later positions helps the earlier ones; the results
  # are stored by k, so the order doesn't change the layout.
  plies <- if (direction == "backward") n:0 else 0:n
  for (k in plies) {
    res <- do.call(engine$analyse, c(list(fen = fen, moves = uci[seq_len(k)]), limits))
    top <- res$final[1L, , drop = FALSE]

    pos$stm[k + 1]      <- engine$stm
    pos$best[k + 1]     <- res$bestmove
    pos$best_san[k + 1] <- if (nrow(top)) top$san else NA_character_
    pos$win[k + 1]      <- if (nrow(top)) top$win else NA_real_
    pos$draw[k + 1]     <- if (nrow(top)) top$draw else NA_real_
    pos$loss[k + 1]     <- if (nrow(top)) top$loss else NA_real_
    # info `nodes` is a running total, so the search's is the largest
    # (none at mate or stalemate, where nothing is searched)
    nodes               <- res$info$nodes[!is.na(res$info$nodes)]
    pos$nodes[k + 1]    <- if (length(nodes)) max(nodes) else NA_real_
    if (identical(top$score_type, "mate")) {
      pos$mate[k + 1] <- top$score_white
    } else {
      pos$cp[k + 1] <- top$score_white
    }
    if (!is.null(bar)) cli::cli_progress_update(id = bar)
  }

  # A mate score of 0 has no sign: the side to move is the one mated
  mated <- ifelse(!is.na(pos$mate) & pos$mate == 0, pos$stm, NA)
  wp    <- win_pct(pos$cp, pos$mate, mated)

  # The engine's win/draw/loss probabilities, turned to White's view
  white_win <- ifelse(pos$stm == "w", pos$win, pos$loss)
  black_win <- ifelse(pos$stm == "w", pos$loss, pos$win)

  ply          <- seq_len(n)
  side         <- pos$stm[ply]                   # side to move = the mover
  wp_before    <- wp[ply]
  wp_after     <- wp[ply + 1]
  sign_mover   <- ifelse(side == "w", 1, -1)
  mover_before <- ifelse(side == "w", wp_before, 100 - wp_before)
  mover_after  <- ifelse(side == "w", wp_after, 100 - wp_after)

  # Centipawns on Lichess's ACPL scale: clipped, with mates at the bound
  cp_clip   <- ifelse(is.na(pos$mate), pmin(pmax(pos$cp, -1000), 1000), sign(pos$mate) * 1000)
  cp_clip[!is.na(pos$mate) & pos$mate == 0] <- ifelse(mated[!is.na(mated)] == "w", -1000, 1000)

  delivers_mate <- !is.na(pos$mate[ply + 1]) & pos$mate[ply + 1] == 0
  is_best       <- uci == pos$best[ply] | delivers_mate
  wp_loss       <- ifelse(is_best, 0, pmax(mover_before - mover_after, 0))
  cp_loss       <- ifelse(
    is_best,
    0,
    pmax(sign_mover * (cp_clip[ply] - cp_clip[ply + 1]), 0)
  )

  out <- data.frame(
    ply              = ply,
    move_no          = fen_move_numbers(fen, n),
    side             = side,
    san              = game$san,
    uci              = uci,
    best_uci         = pos$best[ply],
    best_san         = pos$best_san[ply],
    eval             = pos$cp[ply + 1] / 100,
    mate             = pos$mate[ply + 1],
    white_win        = white_win[ply + 1],
    draw             = pos$draw[ply + 1],
    black_win        = black_win[ply + 1],
    wp_before        = wp_before,
    wp_after         = wp_after,
    wp_loss          = wp_loss,
    cp_loss          = cp_loss,
    accuracy         = ifelse(is_best, 100, move_accuracy(mover_before, mover_after)),
    class            = classify_move(wp_loss / 100, is_best),
    stringsAsFactors = FALSE
  )
  structure(
    out,
    headers    = game$headers,
    start_eval = list(
      cp        = pos$cp[1],
      mate      = pos$mate[1],
      white_win = white_win[1],
      draw      = pos$draw[1],
      black_win = black_win[1]
    ),
    fen        = fen,
    engine     = engine$id,
    limits     = limits,
    options    = args$options,
    nodes      = pos$nodes,
    direction  = direction,
    class      = c("sf_review", "data.frame")
  )
}

#' @rdname analyse_game
#' @export
analyse_pgn <- analyse_game

# ---- Summaries -----------------------------------------------------------

#' Summaries of a game review
#'
#' @description
#' * `game_accuracy()` is Lichess's game accuracy per side: the average of a
#'   volatility-weighted mean and the harmonic mean of the side's move
#'   accuracies. Each move's weight is the standard deviation of White's
#'   Win% over a sliding window (clamped to \eqn{[0.5, 12]}), so moves in
#'   sharp positions count more. The window is a tenth of the game, between
#'   2 and 8 positions.
#' * `move_table()` lays the moves out in pairs, as in a scoresheet: one row
#'   per move number, White's move and evaluation next to Black's.
#' * `summary()` gives one row per side: accuracy, average centipawn loss
#'   (ACPL) and the count of each move class.
#'
#' @param review An `sf_review` from [analyse_game()].
#' @return `game_accuracy()`: named numeric vector, `white` and `black`
#'   (`NaN` for a side with no moves). `move_table()`: data frame with
#'   columns `move`, `white`, `w_eval`, `w_class`, `black`, `b_eval`,
#'   `b_class`. `summary()`: data frame of class `summary.sf_review`.
#' @export
#' @examples
#' # A hand-made review of 1. e4 e5 2. Qh5 Nc6 3. Bc4 Nf6 4. Qxf7#, to show
#' # the summaries without running an engine
#' rv <- structure(
#'   data.frame(
#'     ply       = 1:7,
#'     move_no   = c(1, 1, 2, 2, 3, 3, 4),
#'     side      = c("w", "b", "w", "b", "w", "b", "w"),
#'     san       = c("e4", "e5", "Qh5", "Nc6", "Bc4", "Nf6", "Qxf7#"),
#'     eval      = c(0.3, 0.3, 0.1, 0.2, 0.2, NA, NA),
#'     mate      = c(NA, NA, NA, NA, NA, 1, 0),
#'     wp_before = c(52, 53, 53, 51, 52, 52, 97.5),
#'     wp_after  = c(53, 53, 51, 52, 52, 97.5, 100),
#'     cp_loss   = c(0, 0, 20, 0, 0, 1000, 0),
#'     accuracy  = c(100, 100, 92, 100, 100, 9, 100),
#'     class     = c("best", "best", "good", "best", "best", "blunder", "best")
#'   ),
#'   class = c("sf_review", "data.frame")
#' )
#' game_accuracy(rv)
#' move_table(rv)
#' summary(rv)
game_accuracy <- function(review) {
  wp <- c(review$wp_before[1], review$wp_after)   # White's Win% at every position
  n  <- length(wp)
  w  <- min(max(n %/% 10, 2), 8)                   # window size

  # Lichess pads the start with copies of the first window, so every move
  # has one; then slides the window one position at a time.
  windows <- c(
    rep(list(wp[seq_len(min(w, n))]), max(w - 2, 0)),
    lapply(seq_len(max(n - w + 1, 0)), function(i) wp[i:(i + w - 1)])
  )
  vol     <- vapply(windows, function(x) if (length(x) > 1) stats::sd(x) else 0, 1)
  weights <- pmin(pmax(vol, 0.5), 12)[seq_len(nrow(review))]

  side_acc <- function(s) {
    keep <- review$side == s
    if (!any(keep)) return(NaN)
    a        <- review$accuracy[keep]
    wts      <- weights[keep]
    weighted <- sum(a * wts) / sum(wts)
    harmonic <- length(a) / sum(1 / pmax(a, 1e-6))
    (weighted + harmonic) / 2
  }
  c(white = side_acc("w"), black = side_acc("b"))
}

#' @rdname game_accuracy
#' @export
move_table <- function(review) {
  r   <- as.data.frame(unclass(review), stringsAsFactors = FALSE)
  fmt <- format_eval(r$eval, r$mate)
  w   <- r$side == "w"
  b   <- r$side == "b"
  num <- sort(unique(r$move_no))
  iw  <- match(num, r$move_no[w])
  ib  <- match(num, r$move_no[b])
  data.frame(
    move             = num,
    white            = r$san[w][iw],
    w_eval           = fmt[w][iw],
    w_class          = r$class[w][iw],
    black            = r$san[b][ib],
    b_eval           = fmt[b][ib],
    b_class          = r$class[b][ib],
    stringsAsFactors = FALSE
  )
}

#' @rdname game_accuracy
#' @param object An `sf_review`.
#' @param ... Ignored.
#' @export
summary.sf_review <- function(object, ...) {
  acc <- game_accuracy(object)
  out <- data.frame(
    side             = c("white", "black"),
    moves            = c(sum(object$side == "w"), sum(object$side == "b")),
    accuracy         = unname(acc),
    acpl             = c(side_mean(object, "w", "cp_loss"), side_mean(object, "b", "cp_loss")),
    stringsAsFactors = FALSE
  )
  counts <- table(
    factor(object$side, c("w", "b")),
    factor(object$class, move_classes)
  )
  for (cls in move_classes) out[[cls]] <- as.integer(counts[, cls])
  class(out) <- c("summary.sf_review", "data.frame")
  out
}

#' @export
print.summary.sf_review <- function(x, digits = 1, ...) {
  y <- as.data.frame(unclass(x), stringsAsFactors = FALSE)
  y$accuracy <- round(y$accuracy, digits)
  y$acpl     <- round(y$acpl, digits)
  print(y, row.names = FALSE)
  invisible(x)
}

#' @export
print.sf_review <- function(x, ...) {
  # A subset (e.g. rv[1:5, c("san", "eval")]) is no longer a whole review;
  # print it as the data frame it is.
  need <- c("ply", "move_no", "side", "san", "eval", "mate", "class", "accuracy", "wp_after")
  if (!all(need %in% names(x))) return(NextMethod())

  h <- attr(x, "headers")
  if (all(c("White", "Black") %in% names(h))) {
    cat(h[["White"]], " vs ", h[["Black"]], "\n\n", sep = "")
  }
  print(move_table(x), row.names = FALSE)
  acc <- game_accuracy(x)
  cat(sprintf("\nAccuracy  White %.1f%%  Black %.1f%%\n", acc[1], acc[2]))
  invisible(x)
}

# ---- Helpers -------------------------------------------------------------

# Normalise the `game` argument of analyse_game() and friends to the list
# read_pgn_moves() returns: san, uci, fen, headers.
#
# A character vector is moves when every element is one move token, in SAN
# or UCI (mixed is fine), e.g. c("e4", "e7e5", "Nf3"). Anything else (a
# file path, PGN text as one string or as lines) is read as PGN. A move
# token can't be mistaken for PGN: PGN text has spaces, tags or move
# numbers, and a lone token like "e4" is read as a move even if a file of
# that name happens to exist.
as_game <- function(game, fen = NULL, engine) {
  if (is.list(game)) {
    if (!all(c("san", "uci") %in% names(game))) {
      sf_abort(
        "A `game` list must have `san` and `uci`, as from read_pgn_moves().",
        class = "stockfishR_bad_argument"
      )
    }
  } else if (is.character(game) && length(game) && all(is_move_token(game))) {
    # A bare vector of moves, SAN or UCI
    uci  <- as_uci_moves(game, fen = fen, engine = engine)
    game <- list(
      san     = uci_to_san(uci, fen = fen, engine = engine),
      uci     = uci,
      fen     = fen,
      headers = character()
    )
  } else if (is.character(game) && length(game)) {
    game <- read_pgn_moves(game, engine = engine)
  } else {
    sf_abort(
      "`game` must be a PGN path or text, a read_pgn_moves() list, or a vector of moves.",
      class = "stockfishR_bad_argument"
    )
  }
  if (!is.null(fen)) game$fen <- fen
  if (is.null(game$headers)) game$headers <- character()
  game
}

# Whether strings are single moves in UCI or SAN ("e2e4", "Nf3", "exd5",
# "O-O", "e8=Q+", "Qh4#", "Nf3!?"), as opposed to PGN text or a path.
is_move_token <- function(x) {
  san <- "^([NBRQK]?[a-h]?[1-8]?x?[a-h][1-8](=?[NBRQ])?|[O0]-[O0](-[O0])?)[+#]?[!?]*$"
  !is.na(x) & (is_uci(x) | grepl(san, x))
}

# Whether strings are UCI moves (e2e4, e7e8q).
is_uci <- function(x) grepl("^[a-h][1-8][a-h][1-8][qrbn]?$", x)

# Moves given as SAN or UCI, as UCI. UCI-shaped strings are kept (no SAN
# move looks like "e2e4"); each run of other moves is read as SAN, played
# after the moves before it. The moves passed to san_to_uci() (and so back
# to `$position()`) are then all UCI, so this never recurses more than once.
as_uci_moves <- function(moves, fen = NULL, engine) {
  moves <- as.character(moves)
  san   <- !is_uci(moves)
  while (any(san)) {
    from <- which(san)[1]
    to   <- if (any(!san[from:length(san)])) from + which(!san[from:length(san)])[1] - 2L else length(san)
    run  <- from:to
    moves[run] <- san_to_uci(moves[run], fen = fen, moves = moves[seq_len(from - 1L)], engine = engine)
    san[run]   <- FALSE
  }
  moves
}

# Full-move numbers of n plies played from a FEN (or the start).
fen_move_numbers <- function(fen, n) {
  start <- if (is.null(fen)) 0L else fen_ply(fen)
  (start + seq_len(n) - 1L) %/% 2L + 1L
}

# Evaluations as text: "+0.35", "M+3" (White mates in 3), "#" (mate on the
# board).
format_eval <- function(eval, mate) {
  ifelse(
    is.na(mate),
    ifelse(is.na(eval), NA_character_, sprintf("%+.2f", eval)),
    ifelse(mate == 0, "#", sprintf("M%+d", as.integer(mate)))
  )
}

# Mean of a column over one side's moves (NaN if the side has none).
side_mean <- function(review, side, col) {
  v <- review[[col]][review$side == side]
  if (length(v)) mean(v) else NaN
}
