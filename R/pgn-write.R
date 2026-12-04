# Writing games as PGN text. The inverse of read_pgn_moves(): moves in SAN
# plus tags in, standard PGN out (Seven Tag Roster first, movetext wrapped
# at 80 characters as the PGN standard recommends).

#' Write a game as PGN
#'
#' @description
#' `as_pgn()` builds the PGN text of one game from its moves in SAN and its
#' tags. `write_pgn()` writes one or more games to a file, separated by
#' blank lines, which [read_pgn_moves()] (first game) and any chess GUI can
#' read.
#'
#' The Seven Tag Roster (`Event`, `Site`, `Date`, `Round`, `White`,
#' `Black`, `Result`) always comes first, filled with `"?"` where not
#' given; other tags follow in the order given. A `fen` adds the `SetUp`
#' and `FEN` tags, and numbers the moves from that position.
#'
#' @param san Moves in SAN, e.g. `c("e4", "e5", "Nf3")`.
#' @param tags Named character vector (or list) of PGN tags, e.g.
#'   `c(White = "Morphy", Black = "Anderssen")`.
#' @param result `"1-0"`, `"0-1"`, `"1/2-1/2"` or `"*"` (unfinished or
#'   unknown). Overrides any `Result` in `tags`.
#' @param fen Starting FEN, or `NULL` for the standard starting position
#'   (or the `FEN` in `tags`, if it has one, as in the `headers` of
#'   [read_pgn_moves()]).
#' @return `as_pgn()`: a single string with the PGN, ending in a newline.
#' @export
#' @examples
#' pgn <- as_pgn(
#'   c("e4", "e5", "Qh5", "Nc6", "Bc4", "Nf6", "Qxf7#"),
#'   tags   = c(Event = "Casual game", White = "A", Black = "B"),
#'   result = "1-0"
#' )
#' cat(pgn)
#'
#' # Write it to a file, and read the moves back
#' file <- tempfile(fileext = ".pgn")
#' write_pgn(pgn, file)
#' @examplesIf !is.na(stockfish_path(required = FALSE))
#' read_pgn_moves(file)$san
as_pgn <- function(san, tags = character(), result = "*", fen = NULL) {
  result <- match.arg(result, c("1-0", "0-1", "1/2-1/2", "*"))
  tags   <- unlist(tags)
  if (length(tags) && (is.null(names(tags)) || any(!nzchar(names(tags))))) {
    sf_abort("`tags` must be named.", class = "stockfishR_bad_argument")
  }

  # A FEN among the tags (e.g. the headers of a game read from a PGN) is
  # the starting position, unless `fen` says otherwise: dropping it would
  # number the moves from the standard start, and the PGN would be wrong.
  if (is.null(fen) && "FEN" %in% names(tags)) fen <- unname(tags[["FEN"]])

  # Seven Tag Roster, in its mandated order, then everything else
  str          <- c("Event", "Site", "Date", "Round", "White", "Black", "Result")
  roster       <- stats::setNames(rep("?", length(str)), str)
  roster[["Date"]] <- "????.??.??"
  known        <- intersect(names(tags), str)
  roster[known] <- tags[known]
  roster[["Result"]] <- result
  extra        <- tags[!names(tags) %in% c(str, "SetUp", "FEN")]
  if (!is.null(fen)) extra <- c(extra, SetUp = "1", FEN = trimws(fen))
  all_tags     <- c(roster, extra)

  # Quotes and backslashes inside tag values are escaped, per the standard
  vals <- gsub("([\\\\\"])", "\\\\\\1", all_tags)
  head <- paste0("[", names(all_tags), " \"", vals, "\"]", collapse = "\n")

  paste0(head, "\n\n", pgn_movetext(san, result, fen), "\n")
}

#' @rdname as_pgn
#' @param games For `write_pgn()`: PGN strings from `as_pgn()`, or games
#'   from [self_play()] (whose `$pgn` is used), or a list of either.
#' @param file Path to write to.
#' @param append Append to `file` rather than overwrite it.
#' @return `write_pgn()`: `file`, invisibly.
#' @export
write_pgn <- function(games, file, append = FALSE) {
  if (inherits(games, "sf_game")) games <- list(games)
  if (is.character(games)) games <- as.list(games)   # one game per string
  text <- vapply(games, function(g) {
    if (inherits(g, "sf_game")) g <- g$pgn
    if (!is.character(g) || length(g) != 1L) {
      sf_abort(
        "Each game must be a PGN string or an sf_game from self_play().",
        class = "stockfishR_bad_argument"
      )
    }
    sub("\n*$", "\n", g)   # exactly one trailing newline
  }, "")
  # Games are separated by a blank line, also from those already in the
  # file when appending
  sep <- if (append && file.exists(file) && file.size(file) > 0) "\n" else ""
  cat(sep, paste(text, collapse = "\n"), file = file, append = append, sep = "")
  invisible(file)
}

# Movetext: "1. e4 e5 2. Nf3 ... 1-0", wrapped at 80 characters. A game
# from a position with Black to move starts "12... Nf6".
pgn_movetext <- function(san, result, fen = NULL) {
  start <- if (is.null(fen)) 0L else fen_ply(fen)
  tok   <- character()
  for (i in seq_along(san)) {
    ply <- start + i - 1L                     # plies played before this move
    num <- ply %/% 2L + 1L
    if (ply %% 2L == 0L) {
      tok <- c(tok, paste0(num, "."))         # White's move
    } else if (i == 1L) {
      tok <- c(tok, paste0(num, "..."))       # first move is Black's
    }
    tok <- c(tok, san[i])
  }
  # Keep each move number with the move after it, so a line never ends in
  # "21.": join them with a placeholder that strwrap() won't break at (an
  # underscore, which never occurs in SAN or a result, and is one
  # character wide like the space it stands for).
  glue  <- "_"
  text  <- gsub("(\\.) ", paste0("\\1", glue), paste(c(tok, result), collapse = " "))
  lines <- strwrap(text, width = 80)
  paste(gsub(glue, " ", lines, fixed = TRUE), collapse = "\n")
}
