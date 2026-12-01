# Engine settings for the function-style wrappers.
#
# The search functions (analyse(), analyse_game(), ...) take two kinds of
# engine argument: search limits for `$go()` (depth, nodes, ...) and UCI
# options (MultiPV, Threads, Hash, ...). Each can come from three places,
# in order of precedence:
#
#   1. the call itself: a named formal (the common ones, so they show up in
#      the usage and help pages) or `...` (everything else);
#   2. session defaults, set with sf_options() and kept in `the$settings`;
#   3. the engine's own value (for options) or the wrapper's fallback (for
#      limits, see `fallback_limits` below).
#
# This file is the single place that collects all of that, tells limits
# from options and applies the options:
#
#   * the common formals are named once, in `engine_formals`, and documented
#     once, in analyse() (the other wrappers use @inheritParams analyse);
#   * nothing else is hard-coded: the engine advertises its own options at
#     startup (`$options`), and the search limits are the formals of
#     `$go()`, so a new engine option works without edits here;
#   * session options are set on the engine and left there (so an expensive
#     option like Hash is only changed once), while per-call options are
#     restored when the wrapper returns, even on error or interrupt.
#
# A wrapper does
#
#   args <- engine_args(engine, ...)          # call + session, validated
#   local_engine_options(engine, args$options)
#   do.call(engine$go, args$limits)

# The engine arguments that wrappers list in their signatures, all with
# default `NULL` ("not given"). engine_args() reads whichever of these the
# calling wrapper has. To promote another argument to a formal, add it here,
# document it in analyse(), and add it to the wrappers' signatures.
engine_formals <- c("depth", "nodes", "movetime", "multipv", "threads", "hash")

# Search limits that bound the search. Giving any of these in a call
# replaces all of the session's (so a session `movetime` doesn't cap a
# per-call `depth`); other limits (`timeout`) merge.
budget_limits <- c("depth", "nodes", "movetime", "mate")

# ---- Fallback search limits -------------------------------------------------
#
# An engine search with no bound never returns, so `$go()` insists on one.
# The function-style wrappers are friendlier: when neither the call nor the
# session (sf_options()) bounds the search, they use a modest fallback and
# say so (once per session per kind, see use_fallback_limit()).
#
# This list is the single source of truth for those fallbacks. The code
# reads it through use_fallback_limit(), and the help pages read it through
# fallback_doc(), called from inline roxygen code (`r fallback_doc("search")`),
# so the documented value is generated from this list whenever the docs are
# rebuilt and can't drift from it.
#
# Why not put the fallback in the signatures, e.g. `movetime = 1000` or
# `movetime = default_movetime()`? Because the fallback is a joint default:
# it applies only when *none* of depth, nodes, movetime and mate is given.
# A non-NULL default on one formal would always be "given", so
# `analyse(depth = 20)` would also be capped at one second, and a session
# `sf_options(depth = 12)` would be overridden by the formal. Keeping the
# formals NULL ("not given") and resolving the fallback in one place keeps
# the precedence call > session > fallback intact.
fallback_limits <- list(
  search = list(movetime = 1000),   # analyse(), analyse_moves(), best_move(), evaluate()
  review = list(depth    = 18),     # analyse_game(): same depth for every move
  play   = list(nodes    = 1e5)     # play_engine(): quick, machine-independent replies
)

# `limits` (as from engine_args()) with the fallback for `kind` added when it
# has no bound of its own. The first time each kind of fallback is used in a
# session, a message of class `stockfishR_fallback` says which limit was used
# and how to choose one; suppressMessages() silences it.
use_fallback_limit <- function(limits, kind, fn) {
  if (any(names(limits) %in% budget_limits)) return(limits)
  fb <- fallback_limits[[kind]]
  if (!kind %in% the$fallback_shown) {
    the$fallback_shown <- c(the$fallback_shown, kind)
    msg <- paste0(
      "No search limit given, so ", fn, "() is using ", format_limits(fb), ".\n",
      "Choose one with `depth`, `nodes`, `movetime` or `mate`, or set a\n",
      "session default with sf_options(); see ?", fn, ". (Shown once per session.)"
    )
    message(structure(
      class = c("stockfishR_fallback", "message", "condition"),
      list(message = paste0(msg, "\n"), call = NULL)
    ))
  }
  utils::modifyList(limits, fb)
}

# "`movetime = 1000` (1 second)": a fallback as R code, for the message and
# the help pages.
format_limits <- function(limits) {
  txt <- paste0(
    "`", names(limits), " = ",
    vapply(limits, format, "", scientific = FALSE, USE.NAMES = FALSE), "`",
    collapse = ", "
  )
  if (identical(names(limits), "movetime")) {
    secs <- limits$movetime / 1000
    txt  <- paste0(txt, " (", secs, " second", if (secs != 1) "s", ")")
  }
  txt
}

# For inline roxygen code in the help pages: the fallback for `kind`.
fallback_doc <- function(kind) format_limits(fallback_limits[[kind]])

#' Session defaults for the search functions
#'
#' @description
#' `sf_options()` lists, and sets, the defaults that the search functions
#' ([analyse()], [best_move()], [evaluate()], [analyse_moves()],
#' [analyse_game()], [analyse_move_scores()], [play_engine()], [threats()])
#' use for the rest of the session. It works like base R's [options()]:
#'
#' ```r
#' sf_options()                                  # list everything
#' old <- sf_options(hash = 512, multipv = 5, movetime = 10000)
#' analyse(moves = "e4")                       # hash 512, 5 lines, 10 s
#' analyse(moves = "e4", multipv = 1)          # one line, this call only
#' sf_options(old)                               # back to how it was
#' sf_options(hash = NULL)                       # unset one default
#' ```
#'
#' Two kinds of setting can be given:
#'
#' * **Search limits** (`depth`, `nodes`, `movetime`, `mate`, `timeout`),
#'   passed to `$go()`. A search function that is given any of `depth`,
#'   `nodes`, `movetime` or `mate` uses those *instead of* the session's, so
#'   a session `movetime` doesn't also cap a call's `depth`.
#' * **Engine options**: any UCI option the engine advertises, e.g.
#'   `multipv`, `threads`, `hash`, `skill_level`, `uci_showwdl`. Names are
#'   matched ignoring case, spaces, underscores and dots, so `MultiPV`,
#'   `multipv`, `` `Skill Level` `` and `skill_level` all work. The names
#'   are Stockfish's, not ours (we only lower-case and snake_case them), so
#'   blame the engine for `uci_limitstrength`.
#'
#' Precedence, highest first: an argument of the call itself, then the
#' session default, then the engine's own value (for options) or the
#' function's fallback (for limits: `r fallback_doc("search")` in
#' [analyse()], [analyse_moves()], [best_move()] and [evaluate()];
#' `r fallback_doc("review")` in [analyse_game()]; `r fallback_doc("play")`
#' in [play_engine()]; [analyse_move_scores()] needs a limit). The first
#' time a fallback is used in a session, a message says so.
#'
#' @details
#' **Which engine?** The search functions use the shared engine from
#' [sf_default()] unless they are given `engine = `. An engine you create
#' with `Stockfish$new()` is separate: the functions don't use it unless you
#' pass it, or make it the shared one with `sf_set_default()`. Session
#' defaults apply to whichever engine a function uses. Session engine
#' options are set on that engine and left there, so an expensive change
#' such as `hash` happens once, not on every call; a per-call option is put
#' back when the call returns. Unsetting a session option (`hash = NULL`)
#' returns the shared engine to the engine's own default.
#'
#' The `stockfishR.default_options` R option (see [sf_default()]) is
#' different: it gives the options the shared engine *starts* with.
#'
#' @param ... Settings to change, as `name = value`, or `name = NULL` to
#'   unset one. A single unnamed list (as returned by a previous call) is
#'   also accepted. With nothing, `sf_options()` only lists.
#' @param engine The engine whose option names, types and defaults are used
#'   to check and list settings. Defaults to the shared engine from
#'   [sf_default()].
#' @return With no settings given, a data frame, one row per setting:
#'
#'   | Column    | Meaning |
#'   |-----------|---------|
#'   | `arg`     | the name to use as an argument, e.g. `multipv`, `skill_level` |
#'   | `name`    | the name as the engine spells it, e.g. `MultiPV`, `Skill Level` |
#'   | `kind`    | `"limit"` (a search limit) or `"option"` (a UCI option) |
#'   | `session` | the session default, if one is set (else `NA`) |
#'   | `default` | the engine's own default, or `$go()`'s for a limit |
#'   | `type`    | `spin` (integer), `check` (logical), `combo` (one of `vars`) or `string` |
#'   | `min`, `max` | range of a `spin` option |
#'   | `vars`    | allowed values of a `combo`, separated by a vertical bar |
#'
#'   The options listed are the ones the engine binary advertises, so they
#'   depend on the Stockfish version. Buttons (e.g. `Clear Hash`) are
#'   actions rather than settings and aren't listed; press one with
#'   `engine$set_option()`.
#'
#'   With settings given, the previous values of those settings, invisibly,
#'   as a named list (`NULL` for one that wasn't set), so that
#'   `sf_options(old)` undoes the change.
#' @section Engine strength:
#' Three engine options weaken Stockfish, e.g. for practice games or for
#' modelling weaker play:
#'
#' * `skill_level` (`Skill Level`, 0 to 20): 20 is full strength; lower
#'   levels deliberately pick weaker moves.
#' * `uci_limitstrength` (`UCI_LimitStrength`, `TRUE`/`FALSE`): switches
#'   Elo-based weakening on.
#' * `uci_elo` (`UCI_Elo`): the target strength in Elo, within the range
#'   that [sf_options()] lists for the engine.
#'
#' `uci_elo` only applies when `uci_limitstrength = TRUE`, and then it
#' overrides `skill_level`. How these map to playing strength is the
#' engine's business; see the Stockfish documentation,
#' <https://github.com/official-stockfish/Stockfish/wiki/UCI-&-Commands>.
#'
#' @seealso [sf_default()] for the shared engine; [Stockfish] for the
#'   engine object and `$set_option()`.
#' @export
#' @examples
#' if (!is.na(stockfish_path(required = FALSE))) {
#'   sf_options()
#'   old <- sf_options(depth = 10, multipv = 3)
#'   analyse(moves = "e4")              # depth 10, three lines
#'   analyse(moves = "e4", nodes = 1e4) # nodes instead of depth, three lines
#'   sf_options(old)
#' }
sf_options <- function(..., engine = sf_default()) {
  args <- list(...)
  if (!length(args)) return(settings_table(engine))
  if (length(args) == 1L && is.null(names(args)) && is.list(args[[1L]])) args <- args[[1L]]
  if (!length(args)) return(invisible(list()))

  # Check the names (and resolve option spellings) the same way the search
  # functions do. NULLs (unset) are kept: split_engine_args() only reads
  # the names, and subsetting a list keeps NULL elements.
  split <- split_engine_args(engine, args)
  if ("searchmoves" %in% names(split$limits)) {
    sf_abort(
      "`searchmoves` depends on the position, so it can't be a session default.",
      class = "stockfishR_bad_argument"
    )
  }
  for (nm in names(split$options)) check_option_value(engine, nm, split$options[[nm]])
  new <- c(split$limits, split$options)

  old <- the$settings[names(new)]
  names(old) <- names(new)   # unset ones come back as NULL, under their name
  for (nm in names(new)) {
    if (is.null(new[[nm]])) {
      the$settings[[nm]] <- NULL
      # Put the shared engine back to the engine's own default, rather than
      # leaving the old session value on it
      if (nm %in% names(split$options) && !is.null(the$engine) && the$engine$is_alive()) {
        the$engine$set_option(nm, option_default(the$engine, nm))
      }
    } else {
      the$settings[[nm]] <- new[[nm]]
    }
  }
  invisible(old)
}

# The listing returned by sf_options(): search limits first, then the
# engine's options (without buttons).
settings_table <- function(engine) {
  limits <- setdiff(search_limit_names(), "searchmoves")
  go_def <- formals(Stockfish$public_methods$go)
  opts   <- engine$options
  opts   <- opts[opts$type != "button", , drop = FALSE]
  session <- function(nm) {
    v <- the$settings[[nm]]
    if (is.null(v)) NA_character_ else uci_value(v)
  }
  data.frame(
    arg              = c(limits, arg_name(opts$name)),
    name             = c(limits, opts$name),
    kind             = c(rep("limit", length(limits)), rep("option", nrow(opts))),
    session          = vapply(c(limits, opts$name), session, "", USE.NAMES = FALSE),
    default          = c(
      vapply(limits, function(l) if (is.null(go_def[[l]])) NA_character_ else uci_value(go_def[[l]]), ""),
      opts$default
    ),
    type             = c(rep("spin", length(limits)), opts$type),
    min              = c(rep(NA_real_, length(limits)), opts$min),
    max              = c(rep(NA_real_, length(limits)), opts$max),
    vars             = c(rep("", length(limits)), opts$vars),
    stringsAsFactors = FALSE,
    row.names        = NULL
  )
}

# The engine's advertised default for an option, as an R value.
option_default <- function(engine, name) {
  row <- engine$options[engine$options$name == name, , drop = FALSE]
  switch(
    row$type,
    spin  = as.numeric(row$default),
    check = identical(row$default, "true"),
    row$default
  )
}

# Check a value against the option's type and range before storing it as a
# session default, so a mistake shows up here rather than at a later
# search. (Stockfish itself silently clamps or ignores bad values.) NULL is
# always fine: it unsets.
check_option_value <- function(engine, name, value) {
  if (is.null(value)) return(invisible())
  row <- engine$options[engine$options$name == name, , drop = FALSE]
  ok  <- length(value) == 1L && !is.na(value) && switch(
    row$type,
    spin  = is.numeric(value) && value >= row$min && value <= row$max,
    check = is.logical(value),
    combo = as.character(value) %in% strsplit(row$vars, "|", fixed = TRUE)[[1]],
    TRUE
  )
  if (!ok) {
    want <- switch(
      row$type,
      spin  = paste0("a number from ", row$min, " to ", row$max),
      check = "TRUE or FALSE",
      combo = paste0("one of ", gsub("|", ", ", row$vars, fixed = TRUE)),
      "a single value"
    )
    sf_abort("`", name, "` must be ", want, ".", class = "stockfishR_bad_argument")
  }
  invisible()
}

# Search limits `$go()` accepts: its formal arguments. Read from the method
# so this can't drift from it. `progress` is a display setting rather than
# a limit (it has its own argument in the wrappers), so it's left out.
search_limit_names <- function() setdiff(names(formals(Stockfish$public_methods$go)), "progress")

# The key two names are compared on: lower case, without spaces,
# underscores or dots. "Skill Level", "skill_level" and "skill.level" all
# become "skilllevel".
arg_key <- function(x) gsub("[ _.]", "", tolower(x))

# A UCI option name as an R argument name: "Skill Level" -> "skill_level",
# "UCI_Elo" -> "uci_elo".
arg_name <- function(x) gsub("[^a-z0-9_]+", "_", tolower(x))

# Collect a wrapper's engine arguments: the `engine_formals` it has (those
# not NULL) plus whatever it got in `...`, merged over the session defaults
# from sf_options(). Call it from the wrapper itself, so that `env` is the
# wrapper's frame.
#
# Session options are set on `engine` here and left there (a no-op once the
# engine has them). The per-call options come back in `$options`, for the
# wrapper to apply with local_engine_options().
engine_args <- function(engine, ..., env = parent.frame()) {
  have   <- intersect(engine_formals, ls(env))
  formal <- Filter(Negate(is.null), mget(have, envir = env))
  call   <- split_engine_args(engine, c(formal, list(...)))

  sess     <- the$settings
  is_limit <- names(sess) %in% search_limit_names()
  for (nm in names(sess)[!is_limit]) {
    if (!identical(uci_value(engine$get_option(nm)), uci_value(sess[[nm]]))) {
      engine$set_option(nm, sess[[nm]])
    }
  }

  # A call that bounds its own search drops the session's bounds
  s_lim <- sess[is_limit]
  if (any(names(call$limits) %in% budget_limits)) {
    s_lim <- s_lim[!names(s_lim) %in% budget_limits]
  }
  s_lim[names(call$limits)] <- call$limits
  list(limits = s_lim, options = call$options)
}

# Split `args` (a named list of engine arguments) into search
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
      "; engine options are listed by sf_options().",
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
