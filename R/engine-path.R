# Locating an engine binary.
#
# The package never ships Stockfish itself (it's GPL-3 and platform
# specific), so every engine has to be found on the user's machine. All of
# that logic lives here, in one function, so that the class, the default
# engine and install_stockfish() agree on where engines live.

#' Find a Stockfish binary
#'
#' @description
#' Looks for an engine in the following order and returns the first hit:
#'
#' 1. `options(stockfishR.path = ...)`, if set.
#' 2. The `STOCKFISH_PATH` environment variable, if set (e.g. in
#'    `~/.Renviron`).
#' 3. Engines installed into the package's data directory,
#'    [stockfish_engines_dir()], newest version first. (This is where
#'    [install_stockfish()] puts them.)
#' 4. A `stockfish` executable on the system `PATH`, then a few common
#'    install locations (`/usr/games` for Debian/Ubuntu `apt`, Homebrew's
#'    `bin` directories on macOS).
#'
#' If an option or environment variable is set but points at a file that
#' doesn't exist, that is an error rather than a silent fall-through, since
#' it almost always means a typo.
#'
#' @section Other engines:
#' Any Stockfish binary works, not only those from [install_stockfish()]:
#' older versions (tested with Stockfish 11, the last with only the
#' classical evaluation, and 16 to 19) and forks such as Fairy-Stockfish.
#' Pass its path to `Stockfish$new(path = ...)`, or set the
#' `stockfishR.path` option or `STOCKFISH_PATH` so that [sf_default()] and
#' the search functions use it. The UCI options differ between versions;
#' [sf_options()] lists the ones a binary has.
#'
#' Variant forks connect and play standard chess, but variant positions
#' (`UCI_Variant` other than `chess`) are not supported: the FEN, SAN and
#' PGN code ([print_board()], [san_to_uci()], [read_pgn_moves()], ...) is
#' for standard chess only. Engines not based on Stockfish (e.g. Leela
#' Chess Zero) don't work, since the package uses Stockfish's own `d` and
#' `perft` commands.
#'
#' @param version Optional engine version, e.g. `"17.1"`. If given, only
#'   engines installed under [stockfish_engines_dir()] are considered, and
#'   the one in `stockfish-<version>/` is returned.
#' @param required If `TRUE` (the default), error when no engine is found.
#'   If `FALSE`, return `NA_character_` instead, which is handy for code that
#'   should skip quietly (tests, examples).
#' @return The normalised path to the engine binary, or `NA_character_`.
#' @export
#' @examples
#' stockfish_path(required = FALSE)
stockfish_path <- function(version = NULL, required = TRUE) {
  exe <- if (.Platform$OS.type == "windows") "stockfish.exe" else "stockfish"

  # A specific version can only come from our own install directory, where
  # versions are kept side by side.
  if (!is.null(version)) {
    path <- file.path(stockfish_engines_dir(), paste0("stockfish-", version), exe)
    if (file.exists(path)) return(normalizePath(path))
    return(no_engine(
      required,
      "No Stockfish ", version, " installed under '", stockfish_engines_dir(), "'."
    ))
  }

  # 1-2. Explicit user settings. Checked strictly: a set-but-wrong path is
  # reported rather than skipped.
  explicit <- c(
    `option stockfishR.path` = getOption("stockfishR.path", ""),
    `STOCKFISH_PATH`         = Sys.getenv("STOCKFISH_PATH")
  )
  for (src in names(explicit)) {
    path <- explicit[[src]]
    if (!nzchar(path)) next
    if (file.exists(path)) return(normalizePath(path))
    sf_abort(
      "The ", src, " is set to '", path, "', but no file exists there.",
      class = "stockfishR_no_engine"
    )
  }

  # 3. Engines installed by the package, in numeric version order so that
  # "17.1" beats "17" and "10" beats "9".
  installed <- installed_engines()
  if (length(installed)) return(normalizePath(installed[[1]]))

  # 4. The system PATH, then common locations that aren't always on it.
  on_path <- Sys.which(exe)
  if (nzchar(on_path)) return(normalizePath(on_path))
  common <- c(
    "/usr/games/stockfish",          # Debian / Ubuntu apt package
    "/opt/homebrew/bin/stockfish",   # Homebrew on Apple silicon
    "/usr/local/bin/stockfish"       # Homebrew on Intel macOS, manual installs
  )
  common <- common[file.exists(common)]
  if (length(common)) return(normalizePath(common[[1]]))

  no_engine(
    required,
    "No Stockfish engine found. Run install_stockfish() to download one, ",
    "or install it yourself (e.g. from https://stockfishchess.org/download/) ",
    "and set STOCKFISH_PATH or options(stockfishR.path = ...)."
  )
}

#' Directory for engines installed by stockfishR
#'
#' Engines are kept one per version, as
#' `<dir>/stockfish-<version>/stockfish` (`stockfish.exe` on Windows). The
#' directory is the per-user data directory given by [tools::R_user_dir()],
#' so it survives package reinstalls.
#'
#' @return The directory path (which may not exist yet).
#' @export
#' @examples
#' stockfish_engines_dir()
stockfish_engines_dir <- function() {
  file.path(tools::R_user_dir("stockfishR", which = "data"), "engines")
}

# Paths of engines under stockfish_engines_dir(), newest version first,
# named by version. Empty if none are installed.
installed_engines <- function() {
  dir  <- stockfish_engines_dir()
  exe  <- if (.Platform$OS.type == "windows") "stockfish.exe" else "stockfish"
  subs <- list.files(dir, pattern = "^stockfish-[0-9]+(\\.[0-9]+)*$")
  if (!length(subs)) return(character())

  versions <- sub("^stockfish-", "", subs)
  paths    <- file.path(dir, subs, exe)
  keep     <- file.exists(paths)
  ord      <- order(numeric_version(versions[keep]), decreasing = TRUE)
  out      <- paths[keep][ord]
  names(out) <- versions[keep][ord]
  out
}

# Either error (required = TRUE) or return NA, for stockfish_path().
no_engine <- function(required, ...) {
  if (required) sf_abort(..., class = "stockfishR_no_engine")
  NA_character_
}
