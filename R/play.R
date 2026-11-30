# Play Stockfish from the R console.
#
# A simple loop: show the board, read a move (SAN or UCI), let the engine
# reply. The input function is an argument so the loop can be driven by a
# script in tests, without a person at the keyboard.

#' Play against Stockfish in the console
#'
#' @description
#' Plays a game against the engine, reading your moves from the console.
#' Enter moves in SAN (`Nf3`, `exd5`, `O-O`, `e8=Q`) or UCI (`g1f3`). Other
#' commands: `moves` lists the legal moves, `undo` takes back your last move
#' (and the engine's reply), `resign` or `quit` ends the game.
#'
#' The engine's strength is set for the game and restored afterwards.
#'
#' @param you The side you play, `"white"` or `"black"`.
#' @param elo Engine strength in Elo (see [sf_player()] for the range), or
#'   `NULL` for full strength.
#' @param ... Search limits for the engine's moves, passed to `$go()`.
#'   Defaults to `nodes = 1e5`.
#' @param fen Starting FEN, or `NULL` for the standard start.
#' @param input Function that takes a prompt and returns one line of input.
#'   Defaults to [readline()]; replace it to script a game.
#' @param engine A [Stockfish] object. Defaults to [sf_default()].
#' @return An `sf_game`-like list, invisibly: `san`, `uci`, `result` and
#'   `pgn` (see [as_pgn()]).
#' @export
#' @examples
#' if (interactive() && !is.na(stockfish_path(required = FALSE))) {
#'   play_engine(you = "white", elo = 1500)
#' }
play_engine <- function(
  you    = c("white", "black"),
  elo    = NULL,
  ...,
  fen    = NULL,
  input  = readline,
  engine = sf_default()
) {
  you    <- match.arg(you)
  limits <- list(...)
  if (!length(limits)) limits <- list(nodes = 1e5)

  # Weaken the engine for this game only
  old_limit <- engine$get_option("UCI_LimitStrength")
  old_elo   <- engine$get_option("UCI_Elo")
  on.exit(
    if (engine$is_alive()) {
      engine$set_option("UCI_LimitStrength", old_limit)
      engine$set_option("UCI_Elo", old_elo)
    },
    add = TRUE
  )
  engine$set_option("UCI_LimitStrength", !is.null(elo))
  if (!is.null(elo)) engine$set_option("UCI_Elo", elo)
  engine$new_game()

  me     <- substr(you, 1, 1)
  uci    <- character()
  san    <- character()
  result <- "*"
  keys   <- character()   # repetition keys of the positions before each move

  repeat {
    engine$position(fen = fen, moves = uci)
    legal  <- engine$legal_moves()
    status <- game_status(engine$fen, keys, engine$in_check(), legal, engine$stm, length(uci) > 0)
    if (!is.null(status)) {
      result <- status[1]
      cat("Game over: ", gsub("_", " ", status[2]), " (", result, ")\n", sep = "")
      break
    }

    if (engine$stm == me) {
      engine$board()
      line <- trimws(input("Your move: "))
      cmd  <- tolower(line)
      if (cmd %in% c("quit", "resign")) {
        result <- if (me == "w") "0-1" else "1-0"
        cat("You resign (", result, ")\n", sep = "")
        break
      }
      if (cmd == "moves") {
        cat("Legal moves:", uci_to_san(legal, fen, uci, sequence = FALSE, engine = engine), "\n")
        next
      }
      if (cmd == "undo") {
        # Take back to the last position where it was your move
        back <- if (length(uci) >= 2L) 2L else length(uci)
        uci  <- utils::head(uci, -back)
        san  <- utils::head(san, -back)
        keys <- utils::head(keys, -back)
        next
      }
      mv <- if (line %in% legal) {
        line
      } else {
        hit <- match_san(line, legal, fen_board(engine$fen), engine$stm)
        if (length(hit) == 1L) hit else NA_character_
      }
      if (is.na(mv)) {
        cat("'", line, "' isn't a legal move here. Type `moves` for the list.\n", sep = "")
        next
      }
    } else {
      mv <- do.call(engine$go, limits)$bestmove
    }

    s <- uci_to_san(mv, fen = fen, moves = uci, engine = engine)
    if (engine$stm != me) cat("Stockfish plays ", s, "\n", sep = "")
    keys <- c(keys, repetition_key(engine$fen))
    uci  <- c(uci, mv)
    san  <- c(san, s)
  }

  invisible(list(
    san    = san,
    uci    = uci,
    result = result,
    pgn    = as_pgn(
      san,
      tags   = c(
        Event = "Casual game",
        White = if (me == "w") "You" else engine$id,
        Black = if (me == "b") "You" else engine$id
      ),
      result = result,
      fen    = fen
    )
  ))
}
