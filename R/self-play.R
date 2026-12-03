# Engine vs engine: play Stockfish against itself, each side with its own
# strength and search limits.
#
#   white <- sf_player(elo = 1800)                    # weakened White
#   black <- sf_player()                              # full-strength Black
#   game  <- self_play(white, black, random_plies = 4)   # one game
#
# A player owns a running engine and is reused across games, so a long run
# of games doesn't pay engine start-up each time.
#
# Draw rules are checked here rather than left to the engine, which has no
# notion of a game: threefold repetition, the fifty-move rule and dead
# positions by material (K v K, K + minor v K, same-coloured bishops).

#' A self-play player: an engine plus the settings it plays with
#'
#' @description
#' Starts an engine configured to play at a given strength with given search
#' limits per move. Strength is set with either `elo` (`UCI_LimitStrength` +
#' `UCI_Elo`) or `skill` (`Skill Level`), or neither for full strength.
#'
#' Quit the player's engine when done with `player$engine$quit()` (it is
#' also stopped when garbage collected).
#'
#' @param elo Target strength in Elo, within the range the engine accepts
#'   (Stockfish 16+: 1320 to 3190).
#' @param skill Strength as `Skill Level`, 0 to 20. Give at most one of
#'   `elo` and `skill`.
#' @param limits Search limits per move, passed to `$go()`, e.g.
#'   `list(nodes = 2e5)`, `list(depth = 12)` or `list(movetime = 500)`.
#'   With `elo` or `skill`, the search should reach the depth at which the
#'   weakened move is chosen (up to 20 at the strongest settings).
#' @param threads,hash Engine `Threads` and `Hash` (MB).
#' @param name Label for the PGN; built from the settings if `NULL`.
#' @param path Engine binary; see [stockfish_path()].
#' @param options Further UCI options, as a named list.
#' @return An object of class `sf_player`: a list with `engine` (a running
#'   [Stockfish]), `name`, `elo`, `skill`, `limits`, `threads` and `hash`.
#' @inheritSection sf_options Engine strength
#' @seealso [self_play()].
#' @export
#' @examplesIf !is.na(stockfish_path(required = FALSE))
#' weak   <- sf_player(skill = 0, limits = list(depth = 4))
#' strong <- sf_player(limits = list(depth = 8))
#' set.seed(1)
#' game <- self_play(weak, strong, random_plies = 2)
#' game
#' weak$engine$quit()
#' strong$engine$quit()
sf_player <- function(
  elo     = NULL,
  skill   = NULL,
  limits  = list(nodes = 2e5),
  threads = 1,
  hash    = 16,
  name    = NULL,
  path    = stockfish_path(),
  options = list()
) {
  if (!is.null(elo) && !is.null(skill)) {
    sf_abort("Give at most one of `elo` and `skill`.", class = "stockfishR_bad_argument")
  }
  if (!is.null(skill) && (!is.numeric(skill) || skill < 0 || skill > 20)) {
    sf_abort("`skill` must be between 0 and 20.", class = "stockfishR_bad_argument")
  }
  if (!is.list(limits) || !length(limits) || is.null(names(limits))) {
    sf_abort(
      "`limits` must be a named list with at least one search limit, e.g. list(depth = 10).",
      class = "stockfishR_bad_argument"
    )
  }
  # Checked now rather than at the first move of a game, possibly hours of
  # games later. Engine options go in `options`, not here.
  bad <- setdiff(names(limits), setdiff(search_limit_names(), "searchmoves"))
  if (length(bad) || !any(names(limits) %in% budget_limits)) {
    sf_abort(
      "`limits` takes search limits (",
      paste0("`", budget_limits, "`", collapse = ", "), ", and `timeout`), ",
      "with at least one of the first four",
      if (length(bad)) paste0("; not ", paste0("`", bad, "`", collapse = ", ")),
      ". Engine options go in `options`.",
      class = "stockfishR_bad_argument"
    )
  }
  for (nm in names(limits)) check_limit_value(nm, limits[[nm]])

  limited <- !is.null(elo) || !is.null(skill)
  opts    <- list(
    threads           = threads,
    hash              = hash,
    uci_limitstrength = !is.null(elo),
    skill_level       = if (is.null(skill)) 20 else skill,
    # A weakened engine picks among its top 4 lines internally; reporting
    # the same 4 costs nothing extra and gives the engine's own score for
    # whichever move it picks.
    multipv           = if (limited) 4 else 1
  )
  # `options` may use the engine's spelling (`Skill Level`); match on
  # argument names so it replaces ours rather than duplicating them
  if (length(options)) names(options) <- arg_name(names(options))
  engine <- Stockfish$new(path, utils::modifyList(opts, options))

  if (!is.null(elo)) {
    # The accepted range depends on the engine version, so read it from
    # what the engine advertises rather than hard-coding it
    rng <- engine$options[engine$options$name == "UCI_Elo", c("min", "max")]
    if (!nrow(rng) || !is.numeric(elo) || elo < rng$min || elo > rng$max) {
      engine$quit()
      sf_abort(
        "`elo` must be between ", rng$min, " and ", rng$max, " for ", engine$id, ".",
        class = "stockfishR_bad_argument"
      )
    }
    engine$set_option("UCI_Elo", elo)
  }

  if (is.null(name)) {
    name <- paste0(
      engine$id,
      if (!is.null(elo)) paste0(" (Elo ", elo, ")"),
      if (!is.null(skill)) paste0(" (Skill ", skill, ")")
    )
  }
  structure(
    list(
      engine  = engine,
      name    = name,
      elo     = elo,
      skill   = skill,
      limits  = limits,
      threads = threads,
      hash    = hash
    ),
    class = "sf_player"
  )
}

#' @export
print.sf_player <- function(x, ...) {
  lim <- paste(names(x$limits), unlist(x$limits), sep = " = ", collapse = ", ")
  cat("<sf_player> ", x$name, "\n", sep = "")
  cat("  limits: ", lim, "\n", sep = "")
  cat("  engine: ", if (x$engine$is_alive()) "running" else "stopped", "\n", sep = "")
  invisible(x)
}

#' Play one game between two engine players
#'
#' @description
#' Plays a game between two [sf_player()]s (which may be the same player)
#' and records every move with the mover's own search figures.
#'
#' The game ends at checkmate, stalemate, threefold repetition, the
#' fifty-move rule, a dead position by material (K v K, K + minor v K,
#' bishops all on one colour), or after `max_plies`.
#'
#' @param white,black [sf_player()] objects.
#' @param fen Starting FEN, or `NULL` for the standard start.
#' @param opening Moves to play first (e.g. a fixed opening), before any
#'   random or engine moves, in SAN (e.g. `c("e4", "c5")`) or UCI (e.g.
#'   `c("e2e4", "c7c5")`).
#' @param random_plies Number of uniformly random legal moves to play after
#'   `opening`, for variety between games. Uses R's RNG, so `set.seed()`
#'   makes them reproducible. (Engine moves are only reproducible at full
#'   strength with `threads = 1` and a `nodes` or `depth` limit.)
#' @param max_plies Stop the game, unfinished, after this many plies.
#' @return An object of class `sf_game`, a list with:
#'   * `result`: `"1-0"`, `"0-1"`, `"1/2-1/2"` or `"*"` (unfinished).
#'   * `winner`: `"white"`, `"black"`, `"draw"` or `NA`.
#'   * `termination`: `"checkmate"`, `"stalemate"`, `"threefold"`,
#'     `"fifty_move"`, `"insufficient_material"` or `"max_plies"`.
#'   * `moves`: data frame, one row per ply: `ply`, `move_no`, `side`
#'     (`"w"`/`"b"`), `san`, `uci`, `source` (`"opening"`, `"random"` or
#'     `"engine"`) and, for engine moves, the mover's own estimates:
#'     `score_white` (centipawns, White's view) or `mate_white` (moves to
#'     mate, White's view), `depth`, `nodes`, `time_ms`. For a weakened
#'     engine these come from the deepest line it reported for the move it
#'     chose, and can be `NA` if it reported none.
#'   * `plies`, `fen_start`, `fen_final`, `pgn` (text; see [as_pgn()]).
#'   * `white`, `black`: the players' settings.
#'   * `engine`, `started`, `elapsed_s`.
#' @seealso [write_pgn()] to save games; [analyse_game()] to review one
#'   (`analyse_game(game$pgn)`).
#' @export
#' @examplesIf !is.na(stockfish_path(required = FALSE))
#' white <- sf_player(elo = 1500, limits = list(depth = 6))
#' black <- sf_player(skill = 5, limits = list(depth = 6))
#'
#' # A Sicilian, then two random moves each for variety
#' set.seed(1)
#' game <- self_play(
#'   white,
#'   black,
#'   opening      = c("e4", "c5"),
#'   random_plies = 4,
#'   max_plies    = 80
#' )
#' game
#' game$termination
#' head(game$moves[, c("ply", "san", "source", "score_white", "depth")])
#' cat(game$pgn)
#'
#' # Save it as PGN
#' file <- tempfile(fileext = ".pgn")
#' write_pgn(game, file)
#'
#' white$engine$quit()
#' black$engine$quit()
self_play <- function(
  white,
  black,
  fen          = NULL,
  opening      = character(),
  random_plies = 0,
  max_plies    = 600
) {
  if (!inherits(white, "sf_player") || !inherits(black, "sf_player")) {
    sf_abort(
      "`white` and `black` must be players from sf_player().",
      class = "stockfishR_bad_argument"
    )
  }
  # The opening may be SAN, UCI or both; the game loop works in UCI
  opening <- as_uci_moves(opening, fen = fen, engine = white$engine)
  started <- Sys.time()
  players <- list(w = white, b = black)
  for (p in unique(list(white$engine, black$engine))) p$new_game()

  moves  <- character()
  rows   <- list()
  keys   <- character()   # repetition keys of every position so far
  status <- NULL

  for (ply in seq_len(max_plies + 1L)) {
    # Set the position on the engine whose turn it is
    stm <- fen_field(fen_after_or_start(white$engine, fen, moves), 2L)
    eng <- players[[stm]]$engine
    if (!identical(eng, white$engine)) eng$position(fen = fen, moves = moves)
    cur     <- eng$fen
    checked <- eng$in_check()
    legal   <- eng$legal_moves()
    board   <- fen_board(cur)

    # The previous move gave check: add the mark now that we know
    if (checked && length(rows)) {
      last           <- length(rows)
      rows[[last]]$san <- paste0(rows[[last]]$san, if (length(legal)) "+" else "#")
    }

    # Game over?
    status <- game_status(cur, keys, checked, legal, stm, moved = length(moves) > 0)
    keys   <- c(keys, repetition_key(cur))
    if (!is.null(status)) break
    if (ply > max_plies) {
      status <- c("*", "max_plies")
      break
    }

    # Choose the move
    no_scores <- list(
      score_white = NA_real_,
      mate_white  = NA_real_,
      depth       = NA_integer_,
      nodes       = NA_real_,
      time_ms     = NA_real_
    )
    if (ply <= length(opening)) {
      mv <- opening[ply]
      if (!mv %in% legal) {
        sf_abort(
          "Opening move ", ply, " ('", mv, "') is illegal.",
          class = "stockfishR_illegal_move",
          data  = list(move = mv, index = ply)
        )
      }
      src <- "opening"
      row <- no_scores
    } else if (ply <= length(opening) + random_plies) {
      mv  <- legal[sample.int(length(legal), 1L)]
      src <- "random"
      row <- no_scores
    } else {
      res <- do.call(eng$go, players[[stm]]$limits)
      mv  <- res$bestmove
      src <- "engine"
      row <- played_move_scores(res, mv) %||% no_scores
    }

    rows[[ply]] <- c(
      list(
        ply    = ply,
        side   = stm,
        san    = san_core(mv, legal, board),   # check mark added next ply
        uci    = mv,
        source = src
      ),
      row
    )
    moves <- c(moves, mv)
  }

  moves_df <- if (length(rows)) {
    do.call(rbind, lapply(rows, as.data.frame, stringsAsFactors = FALSE))
  } else {
    data.frame(
      ply              = integer(),
      side             = character(),
      san              = character(),
      uci              = character(),
      source           = character(),
      score_white      = numeric(),
      mate_white       = numeric(),
      depth            = integer(),
      nodes            = numeric(),
      time_ms          = numeric(),
      stringsAsFactors = FALSE
    )
  }
  moves_df$move_no <- fen_move_numbers(fen, nrow(moves_df))
  moves_df         <- moves_df[c("ply", "move_no", setdiff(names(moves_df), c("ply", "move_no")))]

  result   <- status[1]
  settings <- function(p) p[c("name", "elo", "skill", "limits", "threads", "hash")]
  tags     <- c(
    Event = "Stockfish self-play",
    Site  = "stockfishR",
    Date  = format(Sys.Date(), "%Y.%m.%d"),
    White = white$name,
    Black = black$name
  )
  structure(
    list(
      result      = result,
      winner      = switch(result, "1-0" = "white", "0-1" = "black", "1/2-1/2" = "draw", NA_character_),
      termination = status[2],
      moves       = moves_df,
      plies       = length(moves),
      fen_start   = fen %||% start_fen,
      fen_final   = cur,
      pgn         = as_pgn(moves_df$san, tags = tags, result = result, fen = fen),
      white       = settings(white),
      black       = settings(black),
      engine      = white$engine$id,
      started     = started,
      elapsed_s   = as.numeric(difftime(Sys.time(), started, units = "secs"))
    ),
    class = "sf_game"
  )
}

#' @export
print.sf_game <- function(x, ...) {
  cat("<sf_game> ", x$white$name, " vs ", x$black$name, "\n", sep = "")
  cat(
    "  ", x$result, " (", x$termination, ") after ", x$plies, " plies, ",
    sprintf("%.1fs", x$elapsed_s), "\n\n",
    sep = ""
  )
  cat(pgn_movetext(x$moves$san, x$result, if (x$fen_start == start_fen) NULL else x$fen_start), "\n")
  invisible(x)
}

# ---- Helpers -------------------------------------------------------------

start_fen <- "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1"

# Set `engine` to fen + moves and return its FEN.
fen_after_or_start <- function(engine, fen, moves) {
  engine$position(fen = fen, moves = moves)
  engine$fen
}

# The first four FEN fields (board, side to move, castling, en passant):
# positions with the same key are the same for the repetition rule.
repetition_key <- function(fen) {
  paste(utils::head(strsplit(trimws(fen), " +")[[1]], 4L), collapse = " ")
}

# c(result, termination) if the game is over in this position, else NULL.
#
# @param fen     The current position.
# @param keys    Repetition keys of the positions before it.
# @param checked Whether the side to move is in check.
# @param legal   Legal moves.
# @param stm     Side to move.
# @param moved   Whether any move has been played (draw rules apply only
#   then, so a game can start from a position that is already "drawn").
game_status <- function(fen, keys, checked, legal, stm, moved = TRUE) {
  if (!length(legal)) {
    if (checked) return(c(if (stm == "w") "0-1" else "1-0", "checkmate"))
    return(c("1/2-1/2", "stalemate"))
  }
  if (!moved) return(NULL)
  if (sum(keys == repetition_key(fen)) >= 2L) return(c("1/2-1/2", "threefold"))
  halfmove <- suppressWarnings(as.integer(fen_field(fen, 5L)))
  if (!is.na(halfmove) && halfmove >= 100L) return(c("1/2-1/2", "fifty_move"))
  if (insufficient_material(fen)) return(c("1/2-1/2", "insufficient_material"))
  NULL
}

# Dead positions by material: K v K, K + minor v K, and bishops only, all on
# squares of one colour.
insufficient_material <- function(fen) {
  board  <- fen_board(fen)
  pieces <- board[nzchar(board) & !board %in% c("K", "k")]
  if (any(pieces %in% c("P", "p", "R", "r", "Q", "q"))) return(FALSE)
  if (length(pieces) <= 1L) return(TRUE)
  if (all(pieces %in% c("B", "b"))) {
    sq    <- names(pieces)
    shade <- (match(substr(sq, 1, 1), letters) + as.integer(substr(sq, 2, 2))) %% 2
    return(length(unique(shade)) == 1L)
  }
  FALSE
}

# The mover's own score for the move it played, from its search: the final
# line for that move, or failing that (a weakened engine can pick a move
# that dropped out of its final lines) the deepest line starting with it.
# NULL if the engine reported no line for the move.
played_move_scores <- function(res, mv) {
  hit <- res$final[!is.na(res$final$move) & res$final$move == mv, , drop = FALSE]
  if (!nrow(hit)) {
    first <- sub(" .*$", "", res$info$pv)
    hit   <- res$info[!is.na(first) & first == mv, , drop = FALSE]
    if (nrow(hit)) hit <- hit[nrow(hit), , drop = FALSE]
  }
  if (!nrow(hit)) return(NULL)
  mate <- identical(hit$score_type[1], "mate")
  list(
    score_white = if (mate) NA_real_ else hit$score_white[1],
    mate_white  = if (mate) hit$score_white[1] else NA_real_,
    depth       = hit$depth[1],
    nodes       = hit$nodes[1],
    time_ms     = hit$time_ms[1]
  )
}
