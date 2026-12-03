# Example games shipped with the package, in inst/extdata: one PGN file per
# game, annotations stripped.

#' Example games
#'
#' @description
#' stockfishR comes with a few well-known games as PGN files, for examples,
#' vignettes and trying things out. `sf_example()` with no argument lists
#' them; with a name it returns the path to that file, ready for
#' [read_pgn_moves()], [analyse_game()] or [rank_moves()].
#'
#' | File | Game |
#' |------|------|
#' | `double-bongcloud.pgn` | Magnus Carlsen vs Hikaru Nakamura, Magnus Carlsen Invitational (online) 2021, 1/2-1/2 (6 moves, threefold repetition) |
#' | `immortal-game.pgn` | Adolf Anderssen vs Lionel Kieseritzky, London 1851, 1-0 (23 moves) |
#' | `nakamura-carlsen-2016.pgn` | Hikaru Nakamura vs Magnus Carlsen, Speed Chess Championship final (online, 3+2 blitz) 2016, 1-0 (54 moves, checkmate) |
#' | `opera-game.pgn` | Paul Morphy vs Duke Karl / Count Isouard, Paris 1858, 1-0 (17 moves) |
#'
#' @param file Name of an example file, with or without the `.pgn`
#'   extension, or `NULL` to list them all.
#' @return With `file = NULL`, the file names, as a character vector. With a
#'   name, the full path to that file.
#' @export
#' @examples
#' sf_example()                               # the games available
#' game <- sf_example("opera-game")           # a path, for the functions below
#' cat(readLines(game), sep = "\n")
#'
#' if (!is.na(stockfish_path(required = FALSE))) {
#'   moves <- read_pgn_moves(game)
#'   moves$san
#' }
sf_example <- function(file = NULL) {
  dir   <- system.file("extdata", package = "stockfishR", mustWork = TRUE)
  games <- sort(list.files(dir, pattern = "\\.pgn$"))
  if (is.null(file)) return(games)

  if (!is.character(file) || length(file) != 1L || is.na(file)) {
    sf_abort("`file` must be one file name, e.g. \"opera-game\".", class = "stockfishR_bad_argument")
  }
  name <- if (grepl("\\.pgn$", file)) file else paste0(file, ".pgn")
  if (!name %in% games) {
    sf_abort(
      "No example game called \"", file, "\". Available: ",
      paste(sub("\\.pgn$", "", games), collapse = ", "), ".",
      class = "stockfishR_bad_argument"
    )
  }
  file.path(dir, name)
}
