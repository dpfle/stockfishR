# Text diagrams of a position: print_board() and the `sf_board` object it
# returns.
#
# The engine's own `d` command ($board()) prints a board too, but only for
# the engine's current position and in its own boxed format. print_board()
# draws any FEN in the console, the way a chess book prints a diagram:
# White at the bottom (or Black with `flip = TRUE`), letters or Unicode
# piece symbols, and a footer with the side to move and the last move.
#
# Drawing a board isn't specific to Stockfish, so this is a free function,
# not a method. Printing a Stockfish object draws its current position with
# the same code (see `$print()` in engine.R).
#
# Reading a FEN needs no engine, so `print_board(fen)` works without one.
# The engine is only used when `moves` are given, to play them and to say
# whether the side to move is in check.

#' Print a position as a text diagram
#'
#' @description
#' `print_board()` prints the position after playing `moves` from `fen` as a
#' diagram in the console:
#'
#' ```
#' 8  r . b q k b n r
#' 7  p p p p . p p p
#' 6  . . n . . . . .
#' 5  . B . . p . . .
#' 4  . . . . P . . .
#' 3  . . . . . N . .
#' 2  P P P P . P P P
#' 1  R N B Q K . . R
#'
#'    a b c d e f g h
#'
#' Black to move (move 3). Last move: 3. Bb5
#' Castling: KQkq
#' ```
#'
#' White pieces are capitals and Black's lower case, as in a FEN. With
#' `pieces = "unicode"` the pieces are chess symbols instead. They look best
#' in a font that has them; on a dark background the "white" (outlined)
#' symbols can look like the black ones, which is why letters are the
#' default. Outside a UTF-8 locale, letters are used with a warning.
#'
#' Printing a [Stockfish] object also draws its current position.
#'
#' The board is returned invisibly as an `sf_board` object, which prints the
#' same way again; `as.matrix()` gives it as an 8 x 8 character matrix, rank
#' 8 first, with `""` for an empty square.
#'
#' @param fen FEN of the position, or `NULL` for the standard starting
#'   position.
#' @param moves Moves played from `fen`, in SAN or UCI. When given, the
#'   engine plays them (checking that they are legal), and the diagram also
#'   shows the last move in SAN and whether the side to move is in check.
#' @param flip If `TRUE`, draw the board from Black's side (rank 1 at the
#'   top, files h to a).
#' @param pieces `"letters"` (`K Q R B N P`, Black in lower case) or
#'   `"unicode"` (chess symbols). The default can be set with
#'   `options(stockfishR.board_pieces = "unicode")`.
#' @param engine A [Stockfish] object, only used when `moves` are given.
#'   Defaults to [sf_default()].
#' @return Invisibly, an object of class `sf_board`: a list with `fen`,
#'   `last_move` (UCI, or `NA`), `last_san` (SAN, or `NA`) and `check`
#'   (`TRUE`/`FALSE`, or `NA` when no engine was used).
#' @seealso [fen_after()] for just the FEN; `$board()` in [Stockfish] for
#'   the engine's own display.
#' @export
#' @examples
#' print_board()                                 # the starting position
#' print_board(flip = TRUE)                      # from Black's side
#' print_board(pieces = "unicode")
#' board <- print_board("8/8/8/4k3/8/8/4P3/4K3 w - - 0 1")
#' as.matrix(board)["2", ]                           # White's second rank
#'
#' if (!is.na(stockfish_path(required = FALSE))) {
#'   print_board(moves = c("e4", "e5", "Nf3", "Nc6", "Bb5"))
#'   print_board(moves = c("f3", "e5", "g4", "Qh4#"))   # mate
#' }
print_board <- function(
  fen    = NULL,
  moves  = character(),
  flip   = FALSE,
  pieces = getOption("stockfishR.board_pieces", "letters"),
  engine = sf_default()
) {
  b <- as_board(fen, moves, engine)
  print(b, flip = flip, pieces = pieces)
}

# The `sf_board` object for `fen` + `moves`, without printing it.
as_board <- function(fen = NULL, moves = character(), engine = sf_default()) {
  moves <- as.character(moves)
  if (!length(moves)) {
    fen <- fen %||% start_fen
    check_fen(fen)
    return(new_sf_board(fen))
  }

  # Read the position before converting the last move: uci_to_san() leaves
  # the engine one move earlier.
  moves <- as_uci_moves(moves, fen = fen, engine = engine)
  engine$position(fen = fen, moves = moves)
  n     <- length(moves)
  final <- engine$fen
  check <- engine$in_check()
  new_sf_board(
    fen       = final,
    check     = check,
    last_move = moves[n],
    last_san  = uci_to_san(moves[n], fen = fen, moves = moves[-n], engine = engine)
  )
}

new_sf_board <- function(fen, check = NA, last_move = NA_character_, last_san = NA_character_) {
  structure(
    list(
      fen       = fen,
      last_move = last_move,
      last_san  = last_san,
      check     = check
    ),
    class = "sf_board"
  )
}

#' @rdname print_board
#' @param x An `sf_board` object.
#' @param ... Passed on: `flip` and `pieces` for `print()`; ignored by
#'   `as.matrix()`.
#' @export
format.sf_board <- function(
  x,
  flip   = FALSE,
  pieces = getOption("stockfishR.board_pieces", "letters"),
  ...
) {
  pieces <- match.arg(pieces, c("letters", "unicode"))
  if (pieces == "unicode" && !l10n_info()[["UTF-8"]]) {
    # Outside a UTF-8 locale the symbols would print as <U+2654> etc.
    warning("Unicode pieces need a UTF-8 locale; using letters.", call. = FALSE)
    pieces <- "letters"
  }
  m      <- as.matrix(x)
  if (flip) m <- m[8:1, 8:1]

  glyphs <- board_glyphs(pieces)
  cells  <- matrix(glyphs[m], 8, 8)
  cells[m == ""] <- glyphs[["empty"]]

  rows <- paste0(rownames(m), "  ", apply(cells, 1, paste, collapse = " "))
  c(
    rows,
    "",
    paste0("   ", paste(colnames(m), collapse = " ")),
    "",
    board_footer(x)
  )
}

#' @rdname print_board
#' @export
print.sf_board <- function(x, ...) {
  cat(format(x, ...), sep = "\n")
  invisible(x)
}

#' @rdname print_board
#' @export
as.matrix.sf_board <- function(x, ...) {
  m <- matrix(fen_board(x$fen), 8, 8, byrow = TRUE)
  dimnames(m) <- list(as.character(8:1), letters[1:8])
  m
}

# ---- Internal ------------------------------------------------------------

# Display string for each FEN piece letter, plus "empty".
board_glyphs <- function(pieces) {
  if (pieces == "letters") {
    p <- c("K", "Q", "R", "B", "N", "P", "k", "q", "r", "b", "n", "p")
    return(c(stats::setNames(p, p), empty = "."))
  }
  # U+2654..U+2659 are White's pieces, U+265A..U+265F Black's
  c(
    K = "\u2654", Q = "\u2655", R = "\u2656", B = "\u2657", N = "\u2658", P = "\u2659",
    k = "\u265a", q = "\u265b", r = "\u265c", b = "\u265d", n = "\u265e", p = "\u265f",
    empty = "\u00b7"
  )
}

# Lines under the diagram: who is to move, the last move, castling rights
# and the en passant square (when there is one).
board_footer <- function(x) {
  stm  <- fen_field(x$fen, 2L)
  side <- if (identical(stm, "b")) "Black" else "White"
  num  <- suppressWarnings(as.integer(fen_field(x$fen, 6L)))
  if (is.na(num) || num < 1L) num <- 1L

  first <- paste0(
    side, " to move",
    if (isTRUE(x$check)) ", in check",
    " (move ", num, ")."
  )
  if (!is.na(x$last_san)) {
    # The last move was made by the other side: by Black in move num - 1
    # when White is to move, else by White in move num.
    last_no <- if (identical(stm, "w")) paste0(num - 1L, "... ") else paste0(num, ". ")
    first   <- paste0(first, " Last move: ", last_no, x$last_san)
  }

  castle <- fen_field(x$fen, 3L)
  ep     <- fen_field(x$fen, 4L)
  c(
    first,
    paste0("Castling: ", if (is.na(castle) || castle == "-") "none" else castle),
    if (!is.na(ep) && ep != "-") paste0("En passant: ", ep)
  )
}

# Check the board field of a FEN well enough to draw it: 8 ranks of 8
# squares, using only piece letters and digits. (The engine checks the rest
# when the FEN is used for a search.)
check_fen <- function(fen) {
  if (!is.character(fen) || length(fen) != 1L || is.na(fen)) {
    sf_abort("`fen` must be a single string or NULL.", class = "stockfishR_bad_argument")
  }
  board <- strsplit(trimws(fen), " +")[[1]][1]
  ranks <- strsplit(board, "/", fixed = TRUE)[[1]]
  ok    <- length(ranks) == 8L &&
    !grepl("[^KQRBNPkqrbnp1-8/]", board) &&
    all(vapply(ranks, rank_width, 0L) == 8L)
  if (!ok) {
    sf_abort("Not a valid FEN board: '", board, "'.", class = "stockfishR_bad_argument")
  }
  invisible(fen)
}

# Number of squares a FEN rank describes: digits count as that many.
rank_width <- function(rank) {
  ch <- strsplit(rank, "")[[1]]
  d  <- suppressWarnings(as.integer(ch))
  sum(ifelse(is.na(d), 1L, d))
}
