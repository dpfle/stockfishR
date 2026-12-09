# A shared, lazily started engine.
#
# Most of the time one engine is all you need, and passing it to every
# function call is noise. So functions that need an engine take
# `engine = sf_default()`: if you pass one, it's used; if not, they share
# the package's default engine, started on first use.
#
# This is deliberately *not* a singleton: Stockfish$new() can still create
# as many independent engines as you like (different settings, parallel
# work). The default is just one of them, kept in a package-level
# environment.

# Package-level state. An environment, because it's mutable: assigning into
# it from a function changes it for everyone, unlike assigning to a
# variable in the package namespace (which is locked after loading).
the <- new.env(parent = emptyenv())
the$engine         <- NULL
the$fallback_shown <- character()   # fallbacks already announced, see use_fallback_limit()
the$batch_progress <- FALSE         # a batch bar is showing, see batch_progress()

#' The shared default engine
#'
#' @description
#' `sf_default()` returns the package's shared [Stockfish] engine, starting
#' one on first use (or if the previous one has exited). Functions such as
#' [san_to_uci()] use it when no `engine` is passed.
#'
#' `sf_set_default()` replaces the default with an engine of your own, e.g.
#' one with particular options, or clears it with `NULL`. With `version`
#' instead, it starts the default from one of the engines installed by
#' [install_stockfish()] (see [stockfish_installed()]), with the settings
#' described below.
#'
#' The search functions ([analyse()], [analyse_game()], ...) use this
#' engine unless given `engine = `. An engine created with `Stockfish$new()`
#' is independent of it, with its own defaults: pass it explicitly, or make
#' it the default with `sf_set_default()`. To change the shared engine's
#' defaults (search limits such as `depth`, options such as `hash` or
#' `multipv`), see [sf_options()].
#'
#' The engine started by `sf_default()` uses [stockfish_path()] and the
#' settings in `getOption("stockfishR.defaults")`, a named list as for
#' `Stockfish$new()`, which defaults to `list(threads = 1)` so results are
#' reproducible. Set it in your `.Rprofile` for defaults you always want,
#' e.g. `options(stockfishR.defaults = list(threads = 1, hash = 256,
#' depth = 18))`.
#'
#' @param engine A running [Stockfish] object, or `NULL` to clear the
#'   default (the next `sf_default()` call then starts a new one). Leave it
#'   out when giving `version`.
#' @param quit_old Whether to stop the engine being replaced. The default,
#'   `TRUE`, avoids leaving an orphaned process running; set `FALSE` if you
#'   still use the old engine elsewhere.
#' @param version Instead of `engine`: the version of an installed engine to
#'   start as the default, e.g. `"17"` or `"17.1"`, as in the `version`
#'   column of [stockfish_installed()].
#' @return `sf_default()` returns the default engine. `sf_set_default()`
#'   returns the previous default (or `NULL`), invisibly.
#' @export
#' @examplesIf !is.na(stockfish_path(required = FALSE))
#' sf_default()                 # starts the shared engine
#' san_to_uci(c("e4", "c5"))    # ... which this uses
#'
#' # Use a stronger configuration from now on
#' sf_set_default(Stockfish$new(threads = 2, hash = 128, depth = 16))
#' sf_set_default(NULL)         # stop it and clear the default
#'
#' \dontrun{
#' # Switch the default to another installed version
#' sf_set_default(version = "17")
#' }
sf_default <- function() {
  if (is.null(the$engine) || !the$engine$is_alive()) {
    settings   <- getOption("stockfishR.defaults", list(threads = 1))
    the$engine <- Stockfish$new(stockfish_path(), settings)
  }
  the$engine
}

#' @rdname sf_default
#' @export
sf_set_default <- function(engine, quit_old = TRUE, version = NULL) {
  if (!is.null(version)) {
    if (!missing(engine)) {
      sf_abort("Give either `engine` or `version`, not both.", class = "stockfishR_bad_argument")
    }
    engine <- default_from_version(version)
  } else if (missing(engine)) {
    sf_abort(
      "Give an engine (or NULL to clear the default), or a `version`.",
      class = "stockfishR_bad_argument"
    )
  }
  if (!is.null(engine) && !inherits(engine, "Stockfish")) {
    sf_abort("`engine` must be a Stockfish object or NULL.", class = "stockfishR_bad_argument")
  }
  old <- the$engine
  if (quit_old && !is.null(old) && !identical(old, engine)) old$quit()
  the$engine <- engine
  invisible(old)
}

# Start an engine from an installed version, with the same settings that
# sf_default() uses. The error for a version that isn't installed lists the
# installed version codes only: no paths or release file names.
default_from_version <- function(version) {
  if (!(is.character(version) || is.numeric(version)) || length(version) != 1L || is.na(version)) {
    sf_abort("`version` must be a single version such as \"17.1\".", class = "stockfishR_bad_argument")
  }
  version <- as.character(version)
  path    <- stockfish_path(version = version, required = FALSE)
  if (is.na(path)) {
    have <- names(installed_engines())
    sf_abort(
      "Stockfish ", version, " is not installed. ",
      if (length(have)) {
        paste0("Installed: ", paste(have, collapse = ", "), ". ")
      } else {
        "None are installed; see install_stockfish(). "
      },
      "See stockfish_installed().",
      class = "stockfishR_no_engine"
    )
  }
  settings <- getOption("stockfishR.defaults", list(threads = 1))
  Stockfish$new(path, settings)
}

# Stop the default engine when the package is unloaded (e.g. by
# devtools::load_all() reloading it), rather than leaving it orphaned.
.onUnload <- function(libpath) {
  if (!is.null(the$engine)) the$engine$quit()
}
