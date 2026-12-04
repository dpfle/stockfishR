# Move notation: reading PGN, and converting between SAN and UCI.
#
# SAN ("Nxe5+") is what humans and PGN files use; UCI ("f3e5") is what the
# engine speaks. Converting between them needs the board: which piece is on
# which square, and which moves are legal (for disambiguation such as
# "Nbd7"). Rather than reimplementing a chess move generator in R, we ask
# the engine: `go perft 1` lists the legal moves, and `d` prints the FEN and
# whether the side to move is in check. So every conversion also checks each
# move for legality.
#
# The board-reading and matching helpers (fen_board(), match_san(),
# san_core()) are pure functions, tested without an engine.

# ---- Exported conversions ------------------------------------------------

#' Convert moves between SAN and UCI notation
#'
#' @description
#' `san_to_uci()` turns standard algebraic notation (`"Nf3"`, `"exd5"`,
#' `"O-O"`, `"e8=Q+"`) into UCI coordinate notation (`"g1f3"`, `"e4d5"`,
#' `"e1g1"`, `"e7e8q"`). `uci_to_san()` goes the other way, adding
#' disambiguation only where needed and `+`/`#` for check and mate.
#'
#' Both use the engine as the move generator, so every move is also checked
#' for legality. The engine's position is changed while converting and is
#' set back to `fen` + `moves` afterwards.
#'
#' @param san Character vector of SAN moves. Check/mate marks and
#'   annotations (`+`, `#`, `!`, `?`) are optional and ignored.
#' @param uci Character vector of UCI moves.
#' @param fen Starting FEN, or `NULL` for the standard starting position.
#' @param moves Moves already played from `fen` before the moves being
#'   converted, in UCI (or SAN).
#' @param sequence If `TRUE` (the default), the moves are a sequence: each is
#'   played after the one before it, as in a game. If `FALSE`, each move is
#'   a separate alternative from the same position, as for a list of
#'   candidate moves.
#' @param engine A [Stockfish] object. Defaults to the shared engine from
#'   [sf_default()].
#' @return A character vector the same length as the input. For a sequence,
#'   an illegal or ambiguous move is an error (a `stockfishR_illegal_move`
#'   condition naming the move). For alternatives, `san_to_uci()` also
#'   errors, while `uci_to_san()` gives `NA` for an illegal or `NA` move.
#' @export
#' @examplesIf !is.na(stockfish_path(required = FALSE))
#' sf <- Stockfish$new()
#' san_to_uci(c("e4", "e5", "Nf3", "Nc6", "Bb5"), engine = sf)
#' uci_to_san(c("e2e4", "e7e5", "g1f3"), engine = sf)
#'
#' # Alternatives from one position: three first moves for White
#' uci_to_san(c("e2e4", "d2d4", "g1f3"), sequence = FALSE, engine = sf)
#' sf$quit()
san_to_uci <- function(
  san,
  fen      = NULL,
  moves    = character(),
  sequence = TRUE,
  engine   = sf_default()
) {
  san <- as.character(san)
  uci <- character(length(san))
  # Evaluate the engine argument now: if sf_default() fails (no engine
  # installed), on.exit() would otherwise re-run the failed promise and add
  # a confusing "restarting interrupted promise evaluation" warning.
  force(engine)
  on.exit(restore_position(engine, fen, moves), add = TRUE)

  if (!sequence) {
    engine$position(fen = fen, moves = moves)
    return(san_to_uci_here(san, engine))
  }

  # One move at a time: set the position reached so far, find the legal
  # move the SAN refers to, and append it.
  for (k in seq_along(san)) {
    engine$position(fen = fen, moves = c(moves, uci[seq_len(k - 1L)]))
    hit <- match_san(san[k], engine$legal_moves(), fen_board(engine$fen), engine$stm)
    if (length(hit) != 1L) {
      sf_abort(
        sprintf(
          "Move %d (%s%s) is %s in this position.",
          k, move_number_prefix(engine$fen), san[k],
          if (length(hit)) "ambiguous" else "illegal"
        ),
        class = "stockfishR_illegal_move",
        data  = list(move = san[k], index = k)
      )
    }
    uci[k] <- hit
  }
  uci
}

#' @rdname san_to_uci
#' @export
uci_to_san <- function(
  uci,
  fen      = NULL,
  moves    = character(),
  sequence = TRUE,
  engine   = sf_default()
) {
  uci <- as.character(uci)
  san <- rep(NA_character_, length(uci))
  # Evaluate the engine argument now: if sf_default() fails (no engine
  # installed), on.exit() would otherwise re-run the failed promise and add
  # a confusing "restarting interrupted promise evaluation" warning.
  force(engine)
  on.exit(restore_position(engine, fen, moves), add = TRUE)

  prefix <- moves                        # moves played before the k-th move
  engine$position(fen = fen, moves = prefix)

  for (k in seq_along(uci)) {
    m     <- uci[k]
    board <- fen_board(engine$fen)
    legal <- engine$legal_moves()

    if (is.na(m) || !m %in% legal) {
      if (sequence) {
        sf_abort(
          "Move ", k, " ('", m, "') is illegal in this position.",
          class = "stockfishR_illegal_move",
          data  = list(move = m, index = k)
        )
      }
      next   # alternatives: leave NA and move on
    }

    # Play the move to see whether it gives check, and if so whether the
    # opponent has any reply (mate) or not.
    s <- san_core(m, legal, board)
    engine$position(fen = fen, moves = c(prefix, m))
    if (engine$in_check()) s <- paste0(s, if (length(engine$legal_moves())) "+" else "#")
    san[k] <- s

    if (sequence) {
      prefix <- c(prefix, m)             # the new position is the next start
    } else {
      engine$position(fen = fen, moves = prefix)   # back to the shared start
    }
  }
  san
}

#' Read the moves of one game from a PGN
#'
#' @param pgn Path to a PGN file, or the PGN text itself (a character vector
#'   of lines, or one string with embedded newlines). Only the first game is
#'   used. Comments, variations, NAGs and move annotations (`!?` etc.) are
#'   ignored.
#' @param engine A [Stockfish] object, used to resolve and check moves.
#'   Defaults to [sf_default()].
#' @return A list with `san` (moves as written, e.g. `"Nxe5+"`), `uci`
#'   (engine notation, e.g. `"f3e5"`), `fen` (the starting FEN from a `FEN`
#'   tag, or `NULL`) and `headers` (named character vector of the PGN tags).
#' @seealso [as_pgn()] and [write_pgn()] for the reverse.
#' @export
#' @examplesIf !is.na(stockfish_path(required = FALSE))
#' # A PGN file: the Opera Game (1858), shipped with the package
#' path <- system.file("extdata", "opera-game.pgn", package = "stockfishR")
#' game <- read_pgn_moves(path)
#' game$headers[c("White", "Black", "Result")]
#' head(game$san)
#' head(game$uci)
#'
#' # PGN text works too; comments and annotations are dropped
#' pgn <- "1. e4 e5 2. Nf3!? {the usual move} Nc6 3. Bb5 a6 *"
#' ruy <- read_pgn_moves(pgn)
#' ruy$san
read_pgn_moves <- function(pgn, engine = sf_default()) {
  game <- read_pgn_text(pgn)
  list(
    san     = game$san,
    uci     = san_to_uci(game$san, fen = game$fen, engine = engine),
    fen     = game$fen,
    headers = game$headers
  )
}

# The first game of a PGN (a path, or the text) as SAN moves, starting FEN
# (from a `FEN` tag, else NULL) and tags. Text only: the moves are not
# checked or converted, so the caller can choose the starting position.
read_pgn_text <- function(pgn) {
  is_file <- length(pgn) == 1L && !grepl("\n", pgn) && file.exists(pgn)
  text    <- if (is_file) readLines(pgn, warn = FALSE) else pgn
  text    <- unlist(strsplit(text, "\r?\n"))
  # A byte order mark (some Windows tools write one) would hide the first tag
  # (matched as bytes, so it works in any locale)
  if (length(text) && startsWith(text[1], "\xef\xbb\xbf")) {
    text[1] <- rawToChar(charToRaw(text[1])[-(1:3)])
  }

  game    <- split_first_game(text)
  headers <- parse_tags(game$tags)
  san     <- parse_movetext(game$movetext)
  if (!length(san)) sf_abort("No moves found in the PGN.", class = "stockfishR_bad_argument")

  fen <- if ("FEN" %in% names(headers)) unname(headers[["FEN"]]) else NULL
  list(san = san, fen = fen, headers = headers)
}

# ---- Internal: SAN -> UCI ------------------------------------------------

# SAN alternatives in the engine's *current* position, to UCI. Errors naming
# every move that is illegal or ambiguous there.
san_to_uci_here <- function(san, engine) {
  board <- fen_board(engine$fen)
  legal <- engine$legal_moves()
  hits  <- lapply(san, match_san, legal = legal, board = board, stm = engine$stm)
  bad   <- lengths(hits) != 1L
  if (any(bad)) {
    why <- ifelse(lengths(hits[bad]) > 1L, "ambiguous", "illegal")
    sf_abort(
      "Not usable in this position: ", paste0(san[bad], " (", why, ")", collapse = ", "),
      class = "stockfishR_illegal_move",
      data  = list(move = san[bad])
    )
  }
  unlist(hits)
}

# Candidate moves (alternatives in the engine's current position) as UCI.
# Each UCI-shaped string is kept as it is; the rest are read as SAN. Illegal
# UCI moves are caught later, by `$go()`'s `searchmoves` check.
candidates_to_uci <- function(candidates, engine) {
  candidates <- as.character(candidates)
  san        <- !is_uci(candidates)
  if (any(san)) candidates[san] <- san_to_uci_here(candidates[san], engine = engine)
  candidates
}

# The legal UCI move(s) a SAN move refers to: normally exactly one; zero if
# it's illegal; more than one if it's ambiguous (e.g. "Nd7" when both
# knights can go there).
#
# @param san   One SAN move.
# @param legal Legal moves in UCI.
# @param board Named vector of pieces by square, from fen_board().
# @param stm   Side to move, "w" or "b".
match_san <- function(san, legal, board, stm) {
  s     <- sub("[+#!?]+$", "", san)   # check marks and annotations
  from  <- substr(legal, 1, 2)
  to    <- substr(legal, 3, 4)
  promo <- substr(legal, 5, 5)
  king  <- if (stm == "w") "K" else "k"

  # Castling: the king moves two files from e to g (short) or c (long).
  # Accepts both letter O and digit 0.
  if (s %in% c("O-O", "0-0", "O-O-O", "0-0-0")) {
    to_file <- if (nchar(s) == 3L) "g" else "c"
    keep    <- board[from] == king & substr(from, 1, 1) == "e" & substr(to, 1, 1) == to_file
    return(legal[keep])
  }

  # Everything else: [piece][from file][from rank][x]<to square>[=promotion]
  rx <- "^([NBRQK])?([a-h])?([1-8])?x?([a-h][1-8])(=?([NBRQ]))?$"
  if (!grepl(rx, s)) return(character())
  piece     <- sub(rx, "\\1", s)
  piece     <- if (nzchar(piece)) piece else "P"
  if (stm == "b") piece <- tolower(piece)   # FEN: lower case = Black
  from_file <- sub(rx, "\\2", s)
  from_rank <- sub(rx, "\\3", s)
  dest      <- sub(rx, "\\4", s)
  prom      <- tolower(sub(rx, "\\6", s))

  keep <- to == dest &
    board[from] == piece &
    (!nzchar(from_file) | substr(from, 1, 1) == from_file) &
    (!nzchar(from_rank) | substr(from, 2, 2) == from_rank) &
    promo == prom
  legal[keep]
}

# ---- Internal: UCI -> SAN ------------------------------------------------

# SAN of a legal UCI move, without the check/mate suffix (which needs the
# position after the move; uci_to_san() adds it).
san_core <- function(m, legal, board) {
  from        <- substr(m, 1, 2)
  to          <- substr(m, 3, 4)
  promo       <- toupper(substr(m, 5, 5))
  piece       <- toupper(board[[from]])
  file_change <- substr(from, 1, 1) != substr(to, 1, 1)

  # Castling is encoded in UCI as the king moving two files
  file_dist <- abs(match(substr(to, 1, 1), letters) - match(substr(from, 1, 1), letters))
  if (piece == "K" && file_dist == 2L) {
    return(if (substr(to, 1, 1) == "g") "O-O" else "O-O-O")
  }

  # A pawn changing file is always a capture, which covers en passant
  # (where the destination square is empty)
  capture <- nzchar(board[[to]]) || (piece == "P" && file_change)

  if (piece == "P") {
    s <- if (capture) paste0(substr(from, 1, 1), "x", to) else to
    return(if (nzchar(promo)) paste0(s, "=", promo) else s)
  }

  # Disambiguation: other pieces of the same kind that can also reach `to`.
  # SAN prefers the file, then the rank, then the full square.
  lf     <- substr(legal, 1, 2)
  rivals <- unique(lf[substr(legal, 3, 4) == to & lf != from & toupper(board[lf]) == piece])
  dis <- if (!length(rivals)) {
    ""
  } else if (!any(substr(rivals, 1, 1) == substr(from, 1, 1))) {
    substr(from, 1, 1)
  } else if (!any(substr(rivals, 2, 2) == substr(from, 2, 2))) {
    substr(from, 2, 2)
  } else {
    from
  }
  paste0(piece, dis, if (capture) "x", to)
}

# ---- Internal: boards and PGN text ---------------------------------------

# Piece on each square, from the board field of a FEN: a named character
# vector indexed by square ("e1" -> "K"), with "" for empty squares.
fen_board <- function(fen) {
  ranks <- strsplit(strsplit(trimws(fen), " +")[[1]][1], "/", fixed = TRUE)[[1]]
  cells <- unlist(lapply(ranks, function(r) {
    ch <- strsplit(r, "")[[1]]
    # A digit n means n empty squares
    unlist(lapply(ch, function(c) if (grepl("[1-8]", c)) rep("", as.integer(c)) else c))
  }))
  # FEN lists rank 8 first, files a to h within each rank
  names(cells) <- paste0(rep(letters[1:8], 8), rep(8:1, each = 8))
  cells
}

# "12." or "12..." for the move about to be played in a FEN position, for
# error messages that point at the move in PGN terms.
move_number_prefix <- function(fen) {
  n <- suppressWarnings(as.integer(fen_field(fen, 6L)))
  if (is.na(n)) n <- 1L
  paste0(n, if (identical(fen_field(fen, 2L), "b")) "... " else ". ")
}

# Set the engine back to a position, if it's still running. Used in
# on.exit(), so it must not raise a second error over the first.
restore_position <- function(engine, fen, moves) {
  if (engine$is_alive()) try(engine$position(fen = fen, moves = moves), silent = TRUE)
}

# Tag lines and movetext of the first game in a PGN. Lines starting with
# `%` are escape lines, which the PGN standard says to ignore. The
# movetext keeps its line breaks, which end `;` comments (see
# parse_movetext()).
split_first_game <- function(lines) {
  lines      <- lines[!startsWith(lines, "%")]
  is_tag     <- grepl("^\\s*\\[\\w+\\s+\".*\"\\]\\s*$", lines)
  first_move <- which(!is_tag & nzchar(trimws(lines)))[1]
  if (is.na(first_move)) return(list(tags = lines[is_tag], movetext = ""))

  # The game ends where the next game's tags begin
  next_game <- which(is_tag & seq_along(lines) > first_move)[1]
  end       <- if (is.na(next_game)) length(lines) else next_game - 1L
  list(
    tags     = lines[is_tag & seq_along(lines) < first_move],
    movetext = paste(lines[first_move:end], collapse = "\n")
  )
}

# Named character vector from tag lines like [White "Paul Morphy"]. Quotes
# and backslashes escaped with a backslash (as as_pgn() writes them) are
# unescaped.
parse_tags <- function(tag_lines) {
  rx  <- "^\\s*\\[(\\w+)\\s+\"(.*)\"\\]\\s*$"
  out <- gsub("\\\\([\\\\\"])", "\\1", sub(rx, "\\2", tag_lines))
  names(out) <- sub(rx, "\\1", tag_lines)
  out
}

# SAN tokens from PGN movetext, with everything that isn't a move removed.
parse_movetext <- function(movetext) {
  # {comments} (incl. [%clk ...]) and ; comments, which run to the end of
  # the line. One pass, left to right, so a ";" inside braces and a "{"
  # after a ";" are both just comment text.
  x <- gsub("\\{[^}]*\\}|;[^\n]*", " ", movetext, perl = TRUE)
  repeat {                                    # (variations), innermost first
    y <- gsub("\\([^()]*\\)", " ", x)
    if (identical(y, x)) break
    x <- y
  }
  x   <- gsub("\\$[0-9]+", " ", x)            # NAGs: $1, $14, ...
  x   <- gsub("[0-9]+\\.(\\.\\.)?", " ", x)   # move numbers: 12. / 12...
  x   <- gsub("\\be\\.p\\.", " ", x)          # "exd6 e.p."
  tok <- strsplit(trimws(x), "\\s+")[[1]]
  tok <- tok[!tok %in% c("1-0", "0-1", "1/2-1/2", "*", "", "..", "...")]
  sub("[!?]+$", "", tok)                      # annotations: Nf3!, e4?!
}
