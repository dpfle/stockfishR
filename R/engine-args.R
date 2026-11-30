# Engine settings passed through the function-style wrappers.
#
# Wrappers such as analyse() take `...`. Some of those arguments are search
# limits for `$go()` (depth, nodes, ...); the rest are UCI options (MultiPV,
# Threads, Hash, ...) to use for that one call. This file is the single place
# that tells the two apart and applies the options, so that
#
#   * no wrapper hard-codes a list of options: the engine advertises its own
#     at startup (`$options`), and the search limits are the formals of
#     `$go()`. A new engine option, or a new limit added to `$go()`, works
#     everywhere without edits here;
#   * per-call options never stick: they are restored when the wrapper
#     returns, even on error or interrupt.
#
# A wrapper does
#
#   args <- split_engine_args(engine, list(...))
#   local_engine_options(engine, args$options)
#   do.call(engine$go, args$limits)

#' Options the engine accepts
#'
#' @description
#' Lists the UCI options a running engine advertises, with their current
#' values. Any of them can be given to the search functions ([analyse()],
#' [best_move()], [evaluate()], [analyse_moves()], [analyse_game()],
#' [analyse_move_scores()], [play_engine()]) alongside the search limits,
#' and applies to that call only:
#'
#' ```r
#' analyse(moves = "e2e4", depth = 18, multipv = 3)
#' analyse_game(pgn, depth = 14, threads = 4, hash = 256)
#' ```
#'
#' Names are matched ignoring case, spaces, underscores and dots, so
#' `MultiPV`, `multipv`, `` `Skill Level` `` and `skill_level` all work. The
#' `arg` column gives a spelling that needs no backticks.
#'
#' The list comes from the engine binary itself (its reply to `uci`), so it
#' depends on the Stockfish version. To change an option for good rather
#' than for one call, use `engine$set_option()` (e.g.
#' `sf_default()$set_option("Threads", 4)`), or set
#' `options(stockfishR.default_options = ...)` before the default engine
#' starts (see [sf_default()]).
#'
#' @param engine A [Stockfish] object. Defaults to the shared engine from
#'   [sf_default()].
#' @return A data frame, one row per option:
#'
#'   | Column    | Meaning |
#'   |-----------|---------|
#'   | `name`    | the option's UCI name, as the engine spells it |
#'   | `arg`     | the same name as a syntactic R argument name |
#'   | `type`    | `spin` (integer), `check` (logical), `combo` (one of `vars`), `string` or `button` |
#'   | `value`   | current value, as sent to the engine (`NA` for a button) |
#'   | `default` | the engine's default |
#'   | `min`, `max` | range of a `spin` option |
#'   | `vars`    | allowed values of a `combo`, separated by a vertical bar |
#'
#'   Buttons (e.g. `Clear Hash`) are actions, not settings, so they can't be
#'   passed to the search functions; call `engine$set_option()` instead.
#' @seealso [Stockfish] for the engine object and its `$set_option()`.
#' @export
#' @examples
#' if (!is.na(stockfish_path(required = FALSE))) {
#'   engine_options()
#'   analyse(moves = "e2e4", depth = 10, multipv = 3)
#' }
engine_options <- function(engine = sf_default()) {
  opts  <- engine$options
  value <- vapply(
    seq_len(nrow(opts)),
    function(i) {
      if (opts$type[i] == "button") return(NA_character_)
      uci_value(engine$get_option(opts$name[i]))
    },
    ""
  )
  data.frame(
    name             = opts$name,
    arg              = arg_name(opts$name),
    type             = opts$type,
    value            = value,
    default          = opts$default,
    min              = opts$min,
    max              = opts$max,
    vars             = opts$vars,
    stringsAsFactors = FALSE
  )
}

# Search limits `$go()` accepts: its formal arguments. Read from the method
# so this can't drift from it.
search_limit_names <- function() names(formals(Stockfish$public_methods$go))

# The key two names are compared on: lower case, without spaces,
# underscores or dots. "Skill Level", "skill_level" and "skill.level" all
# become "skilllevel".
arg_key <- function(x) gsub("[ _.]", "", tolower(x))

# A UCI option name as an R argument name: "Skill Level" -> "skill_level",
# "UCI_Elo" -> "uci_elo".
arg_name <- function(x) gsub("[^a-z0-9_]+", "_", tolower(x))

# Split `args` (a list, usually `list(...)` from a wrapper) into search
# limits for `$go()` and UCI options for `local_engine_options()`.
#
# Search limits are matched exactly, as R matches arguments. Options are
# matched by arg_key() and returned under the engine's own spelling. Anything
# else is an error naming both sets of valid names.
split_engine_args <- function(engine, args) {
  nms <- names(args)
  if (length(args) && (is.null(nms) || any(!nzchar(nms)))) {
    sf_abort(
      "Search limits and engine options must be named, e.g. `depth = 12` or `multipv = 3`.",
      class = "stockfishR_bad_argument"
    )
  }

  is_limit <- nms %in% search_limit_names()
  limits   <- args[is_limit]
  rest     <- args[!is_limit]
  if (!length(rest)) return(list(limits = limits, options = list()))

  opts <- engine$options
  hit  <- match(arg_key(names(rest)), arg_key(opts$name))
  if (anyNA(hit)) {
    bad <- names(rest)[is.na(hit)]
    sf_abort(
      "Unknown argument", if (length(bad) > 1) "s", ": ", paste0("`", bad, "`", collapse = ", "),
      ". Search limits are ", paste0("`", search_limit_names(), "`", collapse = ", "),
      "; engine options are listed by engine_options().",
      class = "stockfishR_bad_argument",
      data  = list(argument = bad)
    )
  }
  if (any(opts$type[hit] == "button")) {
    sf_abort(
      "`", opts$name[hit][opts$type[hit] == "button"][1], "` is a button, not a setting; ",
      "press it with engine$set_option() instead.",
      class = "stockfishR_bad_argument"
    )
  }
  names(rest) <- opts$name[hit]
  if (anyDuplicated(names(rest))) {
    sf_abort(
      "Option `", names(rest)[anyDuplicated(names(rest))], "` is given more than once.",
      class = "stockfishR_bad_argument"
    )
  }
  list(limits = limits, options = rest)
}

# Set UCI options until the calling function returns, then put the previous
# values back. `options` is a named list (names are resolved by
# `$set_option()`, so any case works). Options already at the requested
# value are left alone, so calling this in a loop costs nothing, and changes
# that are expensive in the engine (Hash reallocates and clears the table)
# only happen when needed.
#
# The restore is registered with on.exit() in `envir`, the caller's frame,
# the same trick as withr::defer(): it runs on normal return, error and
# interrupt alike. Options are restored in reverse order of setting.
local_engine_options <- function(engine, options, envir = parent.frame()) {
  if (!length(options)) return(invisible(list()))
  old <- list()
  for (nm in names(options)) {
    prev <- engine$get_option(nm)
    if (identical(uci_value(prev), uci_value(options[[nm]]))) next
    engine$set_option(nm, options[[nm]])
    old[[nm]] <- prev
  }
  if (!length(old)) return(invisible(list()))

  restore <- function() {
    if (!engine$is_alive()) return(invisible())
    for (nm in rev(names(old))) engine$set_option(nm, old[[nm]])
  }
  do.call(base::on.exit, list(substitute(restore()), add = TRUE, after = FALSE), envir = envir)
  invisible(old)
}
