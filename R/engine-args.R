# Engine settings: search limits and UCI options, for engines and wrappers.
#
# There are two kinds of engine setting: search limits for `$go()` (depth,
# nodes, ...) and UCI options (MultiPV, Threads, Hash, ...). Users don't
# need to know which is which: both are given by name, flat, in snake_case
# (`multipv`, `skill_level`), to the search functions (analyse(), ...),
# to Stockfish$new() and to $set_defaults() / sf_options(). The precedence
# is the same for both, highest first:
#
#   1. the call itself: a named formal (the common ones, so they show up in
#      the usage and help pages) or `...` (everything else). One-off: an
#      option is restored when the call returns;
#   2. the engine's defaults, set at Stockfish$new(), with
#      $set_defaults() or (for the shared engine) sf_options(). A default
#      option is simply the option's value on the engine; default limits
#      are kept on the engine object (private$limits);
#   3. for limits, the wrapper's fallback (see `fallback_limits` below).
#
# The rule for users: arguments to a call apply to that call only;
# defaults change only through a setter.
#
# This file is the single place that collects all of that, tells limits
# from options and applies the options:
#
#   * the common formals are named once, in `engine_formals`, and documented
#     once, in analyse() (the other wrappers use @inheritParams analyse);
#   * nothing else is hard-coded: the engine advertises its own options at
#     startup (`$options`), and the search limits are the formals of
#     `$go()`, so a new engine option works without edits here;
#   * per-call options are restored when the wrapper returns, even on error
#     or interrupt.
#
# A wrapper does
#
#   args <- engine_args(engine, ...)          # call + engine defaults, validated
#   local_engine_options(engine, args$options)
#   do.call(engine$go, args$limits)

# The engine arguments that wrappers list in their signatures, all with
# default `NULL` ("not given"). engine_args() reads whichever of these the
# calling wrapper has. To promote another argument to a formal, add it here,
# document it in analyse(), and add it to the wrappers' signatures.
engine_formals <- c("depth", "nodes", "movetime", "multipv", "threads", "hash")

# Search limits that bound the search. Giving any of these in a call
# replaces all of the engine's default ones (so a default `movetime` doesn't
# cap a per-call `depth`); other limits (`timeout`) merge.
budget_limits <- c("depth", "nodes", "movetime", "mate")

# ---- Fallback search limits -------------------------------------------------
#
# An engine search with no bound never returns, so `$go()` insists on one.
# The function-style wrappers are friendlier: when neither the call nor the
# engine's defaults bound the search, they use a modest fallback and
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
# `analyse(depth = 20)` would also be capped at one second, and an engine
# default `depth = 12` would be overridden by the formal. Keeping the
# formals NULL ("not given") and resolving the fallback in one place keeps
# the precedence call > engine defaults > fallback intact.
fallback_limits <- list(
  search = list(movetime = 1000),   # analyse(), compare_moves(), best_move(), position_eval()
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
      "default with sf_options(); see ?", fn, ". (Shown once per session.)"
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

#' List and set the engine's defaults
#'
#' @description
#' `sf_options()` lists every setting the search functions ([analyse()],
#' [best_move()], [position_eval()], [compare_moves()], [analyse_game()],
#' [rank_moves()], [play_engine()], [threats()]) accept, and sets the
#' shared engine's defaults for them. It works like base R's [options()]:
#'
#' ```r
#' sf_options()                                # list everything
#' old <- sf_options(hash = 512, multipv = 5, movetime = 10000)
#' analyse(moves = "e4")                       # hash 512, 5 lines, 10 s
#' analyse(moves = "e4", multipv = 1)          # one line, this call only
#' analyse(moves = "e4")                       # five lines again
#' sf_options(old)                             # back to how it was
#' sf_options(hash = NULL)                     # unset one default
#' ```
#'
#' **The rule:** an argument to a function call applies to that call only,
#' as with `print(x, digits = 3)`. Defaults change only through a setter:
#' `sf_options()` for the shared engine, `$set_defaults()` for any engine
#' (`sf_options(...)` is `sf_default()$set_defaults(...)`), or settings
#' given to `Stockfish$new()` when the engine is created.
#'
#' Two kinds of setting can be given, by name, in the same way:
#'
#' * **Search limits** say when a search stops: `depth`, `nodes`,
#'   `movetime`, `mate`, and `timeout` (how long R waits for the result).
#'   They belong to a search, not to the engine. A search that is given
#'   any of `depth`, `nodes`, `movetime` or `mate` uses those *instead of*
#'   the default ones, so a default `movetime` doesn't also cap a call's
#'   `depth`.
#' * **Engine options** configure the engine itself: any UCI option the
#'   engine advertises, e.g.
#'   `multipv`, `threads`, `hash`, `skill_level`, `uci_showwdl`. Names are
#'   matched ignoring case, spaces, underscores and dots, so `MultiPV`,
#'   `multipv`, `` `Skill Level` `` and `skill_level` all work. The
#'   argument name is the engine's option name in snake_case (for one
#'   style across the R interface), converted back to the engine's
#'   spelling internally: `UCI_LimitStrength` is `uci_limitstrength`.
#'
#' Precedence, highest first: an argument of the call itself, then the
#' engine's default, then the engine's own value (for options) or the
#' function's fallback (for limits: `r fallback_doc("search")` in
#' [analyse()], [compare_moves()], [best_move()] and [position_eval()];
#' `r fallback_doc("review")` in [analyse_game()]; `r fallback_doc("play")`
#' in [play_engine()]; [rank_moves()] needs a limit). The first
#' time a fallback is used in a session, a message says so.
#'
#' @details
#' **Defaults belong to an engine.** The search functions use the shared
#' engine from [sf_default()] unless they are given `engine = `, and
#' `sf_options()` changes that engine's defaults. An engine you create with
#' `Stockfish$new()` has its own:
#'
#' ```r
#' deep <- Stockfish$new(depth = 24, threads = 4, hash = 1024)
#' analyse(moves = "e4", engine = deep)        # depth 24, 4 threads
#' sf_options(depth = 12, engine = deep)       # same as deep$set_defaults(depth = 12)
#' ```
#'
#' A default option is set on the engine and left there, so an expensive
#' change such as `hash` happens once, not on every call; a per-call option
#' is put back when the call returns. Unsetting a default option
#' (`hash = NULL`) returns the engine to the engine's own default.
#'
#' The shared engine starts with the settings in the `stockfishR.defaults`
#' R option (see [sf_default()]), so defaults you always want can go in
#' your `.Rprofile`. Replacing the shared engine (`sf_set_default()`)
#' replaces its defaults too.
#'
#' @param ... Settings to change, as `name = value`, or `name = NULL` to
#'   unset one. A single unnamed list (as returned by a previous call) is
#'   also accepted. With nothing, `sf_options()` only lists.
#' @param engine The engine whose defaults are listed or set. Defaults to
#'   the shared engine from [sf_default()].
#' @return With no settings given, a data frame, one row per setting:
#'
#'   | Column    | Meaning |
#'   |-----------|---------|
#'   | `arg`     | the name to use as an argument, e.g. `multipv`, `skill_level` |
#'   | `name`    | the name as the engine spells it, e.g. `MultiPV`, `Skill Level` |
#'   | `kind`    | `"limit"` (when a search stops) or `"option"` (how the engine is set up); see the description |
#'   | `value`   | the engine's default, if one is set (else `NA`, and `default` applies) |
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
#'   engine object, `$set_defaults()` and `$defaults`.
#' @export
#' @examplesIf !is.na(stockfish_path(required = FALSE))
#' sf_options()
#' old <- sf_options(depth = 10, multipv = 3)
#' analyse(moves = "e4")              # depth 10, three lines
#' analyse(moves = "e4", nodes = 1e4) # nodes instead of depth, this call only
#' sf_options(old)
sf_options <- function(..., engine = sf_default()) {
  if (!...length()) return(settings_table(engine))
  engine$set_defaults(...)
}

# The listing returned by sf_options(): search limits first, then the
# engine's options (without buttons).
settings_table <- function(engine) {
  limits <- setdiff(search_limit_names(), "searchmoves")
  opts   <- engine$options
  opts   <- opts[opts$type != "button", , drop = FALSE]
  args   <- c(limits, arg_name(opts$name))
  def    <- engine$defaults
  value  <- function(nm) {
    v <- def[[nm]]
    if (is.null(v)) NA_character_ else uci_value(v)
  }
  data.frame(
    arg              = args,
    name             = c(limits, opts$name),
    kind             = c(rep("limit", length(limits)), rep("option", nrow(opts))),
    value            = vapply(args, value, "", USE.NAMES = FALSE),
    default          = c(ifelse(limits == "timeout", uci_value(go_timeout), NA_character_), opts$default),
    type             = c(rep("spin", length(limits)), opts$type),
    min              = c(rep(NA_real_, length(limits)), opts$min),
    max              = c(rep(NA_real_, length(limits)), opts$max),
    vars             = c(rep("", length(limits)), opts$vars),
    stringsAsFactors = FALSE,
    row.names        = NULL
  )
}

# Seconds `$go()` waits for the engine's answer when neither the call nor
# the engine's defaults give a `timeout`.
go_timeout <- 3600

# Options whose default in stockfishR differs from the engine's, applied
# when an engine starts (see Stockfish's private start()). Only options
# that change what the engine reports, never how it plays or searches.
#
# UCI_ShowWDL: the engine adds its own win/draw/loss probabilities to every
# scored `info` line, which the search results carry as `win`, `draw` and
# `loss`. stockfishR reports the engine's model rather than computing its
# own from the evaluation, so it asks for them by default.
package_option_defaults <- list(UCI_ShowWDL = TRUE)

# The engine's advertised default for an option, as an R value (with
# stockfishR's own defaults in place, see package_option_defaults).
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
# not NULL) plus whatever it got in `...`, with the engine's default search
# limits filled in (see merge_limits()). Call it from the wrapper itself, so
# that `env` is the wrapper's frame.
#
# The engine's default options are already on the engine, so only the
# per-call options come back in `$options`, for the wrapper to apply with
# local_engine_options().
engine_args <- function(engine, ..., env = parent.frame()) {
  have   <- intersect(engine_formals, ls(env))
  formal <- Filter(Negate(is.null), mget(have, envir = env))
  call   <- split_engine_args(engine, c(formal, list(...)))
  list(limits = merge_limits(call$limits, engine$defaults), options = call$options)
}

# The search limits a call uses: its own `limits`, over the default ones in
# `defaults` (a list as from `engine$defaults`, which may also hold
# options). A call that bounds its own search drops all of the default
# bounds, so a default `movetime` doesn't also cap a call's `depth`.
# `$go()` applies the same rule.
merge_limits <- function(limits, defaults) {
  d <- defaults[intersect(names(defaults), search_limit_names())]
  if (any(names(limits) %in% budget_limits)) d <- d[!names(d) %in% budget_limits]
  d[names(limits)] <- limits
  d
}

# Settings given as `...`: named values, or unnamed lists of them (e.g. a
# saved configuration, or what sf_options() returned), spliced in. Unnamed
# non-lists are kept, for split_engine_args() to reject.
splice_settings <- function(args) {
  nms <- names(args) %||% rep("", length(args))
  out <- list()
  for (i in seq_along(args)) {
    out <- if (!nzchar(nms[i]) && is.list(args[[i]])) c(out, args[[i]]) else c(out, args[i])
  }
  out
}

# Check a search limit, given to a search or stored as a default. The
# bounds (depth, nodes, movetime, mate) must be positive whole numbers:
# Stockfish reads them as integers and treats 0 (or a value it can't read,
# such as "NA" or "0.5") as "no limit", so the search would never end.
# `timeout` is R's own and only needs to be positive. NULL is fine (not
# given, or unset).
check_limit_value <- function(name, value) {
  if (is.null(value)) return(invisible())
  whole <- name %in% budget_limits
  ok    <- is.numeric(value) && length(value) == 1L && !is.na(value) &&
    is.finite(value) && value > 0 && (!whole || value == round(value))
  if (!ok) {
    sf_abort(
      "`", name, "` must be a single positive ", if (whole) "whole ", "number.",
      class = "stockfishR_bad_argument",
      data  = list(argument = name)
    )
  }
  invisible()
}

# "depth = 12, skill_level = 5, uci_showwdl = TRUE": settings as R code,
# for printing an engine.
format_settings <- function(x) {
  val <- vapply(
    x,
    function(v) if (is.character(v)) encodeString(v, quote = "\"") else format(v, scientific = FALSE),
    ""
  )
  paste(names(x), val, sep = " = ", collapse = ", ")
}

# ---- Name clashes -------------------------------------------------------------
#
# Engine options are passed by name alongside the functions' own arguments,
# so an option whose name matched one of those arguments (an engine with an
# option called `Fen` or `Engine`, say) would be swallowed by the argument
# and couldn't be given that way. Search limits are matched before options,
# so an option named like a limit is shadowed too. Stockfish has no such
# option, but the set depends on the binary (and on forks), so each engine
# checks at startup and warns.

# Argument names an engine option can't use: every argument of the
# functions that take settings by name, other than the option formals
# themselves (`multipv`, `threads`, `hash`) and `...`, plus the search
# limits.
reserved_arg_names <- function() {
  fns <- list(
    analyse_position,
    compare_moves,
    best_move,
    position_eval,
    threats,
    analyse_game,
    rank_moves,
    play_engine,
    sf_options,
    Stockfish$public_methods$initialize,
    Stockfish$public_methods$analyse,
    Stockfish$public_methods$compare_moves
  )
  nms <- unique(unlist(lapply(fns, function(f) names(formals(f)))))
  union(setdiff(nms, c("...", "multipv", "threads", "hash")), search_limit_names())
}

# Warn (class `stockfishR_option_clash`) about any option in `options` (an
# engine's `$options`) that can't be given by name because of a clash.
warn_option_clashes <- function(options, id) {
  settable <- options$type != "button"
  hit      <- options$name[settable & arg_key(options$name) %in% arg_key(reserved_arg_names())]
  if (!length(hit)) return(invisible(character()))
  warning(structure(
    class = c("stockfishR_option_clash", "warning", "condition"),
    list(
      message = paste0(
        id, " has option", if (length(hit) > 1) "s", " ",
        paste0("`", hit, "`", collapse = ", "),
        " named like an argument of stockfishR's functions, so it can't be ",
        "given by name. Set it with engine$set_option() instead."
      ),
      call = NULL
    )
  ))
  invisible(hit)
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
  if (anyDuplicated(names(limits))) {
    sf_abort(
      "`", names(limits)[anyDuplicated(names(limits))], "` is given more than once.",
      class = "stockfishR_bad_argument"
    )
  }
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
