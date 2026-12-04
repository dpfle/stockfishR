# The Stockfish R6 class: one running engine process, driven over UCI.
#
# How the pieces fit together
# ---------------------------
# * The engine is a child process started with processx. We write UCI
#   commands to its stdin and read its replies from stdout, line by line.
# * UCI is asynchronous: the engine answers when it's ready, and most
#   commands (`position`, `setoption`, `ucinewgame`) print nothing at all.
#   To know a command has been processed we follow it with `isready`, which
#   the engine always answers with `readyok` once it has caught up. That's
#   what sync() does.
# * Everything we read goes through private$read_until(), which blocks until
#   a line matches a pattern (e.g. "^bestmove"). Lines that arrive after the
#   match are kept in private$buffer for the next read, so no output is lost
#   or misattributed between commands.
# * R6 gives reference semantics: `sf2 <- sf` is the *same* engine, and
#   methods modify the object in place. That matches reality -- there's one
#   process with one current position -- which is why this is R6 rather
#   than S7 (whose objects are values that are copied on modification).

#' Stockfish engine
#'
#' @description
#' One running Stockfish process, driven over UCI (the Universal Chess
#' Interface) through stdin/stdout pipes.
#'
#' Create one with `Stockfish$new()`. The object owns the process: it is
#' stopped by `$quit()`, or automatically when the object is garbage
#' collected or R exits. Several engines can run at once (e.g. with
#' different settings, or for parallel work); for a shared engine that the
#' package's functions use by default, see [sf_default()].
#'
#' @details
#' **Synchronous by design.** Commands that change engine state
#' (`$set_option()`, `$new_game()`, `$position()`) wait for the engine to
#' acknowledge them before returning, so an error surfaces at the call that
#' caused it. `$go()` blocks until the search finishes.
#'
#' **Illegal moves.** `$position()` checks that every move was applied. Old
#' engines (Stockfish 16 and earlier) silently stop at an illegal move; that
#' is detected and reported as a `stockfishR_illegal_move` error, and the
#' engine is left in the position reached before the bad move. Newer engines
#' (Stockfish 17 and later) exit on an illegal move; `$position()` then
#' restarts the engine (same options, starting position) and raises the same
#' `stockfishR_illegal_move` error. They also exit on a malformed FEN; that
#' is reported as a `stockfishR_engine_dead` error, after which `$restart()`
#' starts a fresh process with the same options.
#'
#' **Scores** are reported from the side to move's point of view, as UCI
#' specifies. Search results add `score_white`, the same score from White's
#' point of view, which is usually what you want for plotting a game.
#'
#' **Reproducibility.** With `Threads = 1`, a `nodes` limit and a cleared
#' hash (`$new_game()`), the same position gives the same result every time.
#' Time-based limits (`movetime`) and multiple threads do not.
#'
#' @examplesIf !is.na(stockfish_path(required = FALSE))
#' # Settings given here are this engine's defaults
#' sf <- Stockfish$new(threads = 1, hash = 16, depth = 12)
#' sf
#'
#' # Search the position after 1. e4 e5 2. Nf3 (to depth 12)
#' search <- sf$analyse(moves = c("e4", "e5", "Nf3"))
#' search$bestmove
#' search$final
#'
#' # Arguments to a search apply to that search only ...
#' sf$analyse(moves = c("e4", "e5", "Nf3"), depth = 8, multipv = 3)
#' # ... defaults change only through the setter
#' old <- sf$set_defaults(depth = 10, multipv = 2)
#' sf$defaults
#' sf$set_defaults(old)   # undo
#'
#' # Compare a few candidate moves for Black
#' sf$compare_moves(
#'   candidates = c("Nc6", "d6", "f6"),
#'   moves      = c("e4", "e5", "Nf3"),
#'   depth      = 10
#' )
#'
#' sf$quit()
#' @export
Stockfish <- R6::R6Class(
  classname = "Stockfish",
  cloneable = FALSE,   # cloning would share one process between two objects

  # ---- Active bindings ---------------------------------------------------
  # Read-only fields. Each is a function that R6 calls on access; assigning
  # to one is an error, so the object's view of the engine can't drift from
  # the engine's actual state.
  active = list(
    #' @field path Normalised path to the engine binary (read-only). Not
    #'   shown by `print()`; use `sf$path` (or `sf_default()$path` for the
    #'   shared engine) to see which binary is running.
    path = function(value) {
      if (!missing(value)) read_only("path")
      private$.path
    },

    #' @field id Engine name as reported by the engine, e.g.
    #'   `"Stockfish 17.1"` (read-only).
    id = function(value) {
      if (!missing(value)) read_only("id")
      private$.id
    },

    #' @field options Data frame of the UCI options the engine advertises,
    #'   one row per option: `name`, `type` (`spin`, `check`, `combo`,
    #'   `button`, `string`), `default`, `min`, `max`, and `vars` (the
    #'   allowed values of a `combo`, separated by `|`). Read-only; use
    #'   `$set_option()` to change a value and `$get_option()` to read one.
    #'   `default` is the engine's own, except that stockfishR turns
    #'   `UCI_ShowWDL` on by default, so searches report the engine's
    #'   win/draw/loss probabilities (see [sf_search]).
    options = function(value) {
      if (!missing(value)) read_only("options")
      private$.options
    },

    #' @field defaults This engine's defaults, as a named list (read-only):
    #'   the default search limits, then every engine option whose value
    #'   differs from the engine's own default, under the argument names
    #'   used by `$set_defaults()` (e.g. `depth`, `multipv`, `skill_level`).
    #'   Change them with `$set_defaults()`.
    defaults = function(value) {
      if (!missing(value)) {
        sf_abort(
          "`defaults` is read-only; change it with `$set_defaults()`.",
          class = "stockfishR_read_only"
        )
      }
      lim  <- private$limits[intersect(search_limit_names(), names(private$limits))]
      opts <- private$values
      if (length(opts)) {
        row  <- match(names(opts), private$.options$name)
        same <- vapply(
          seq_along(opts),
          function(i) identical(uci_value(opts[[i]]), private$.options$default[row[i]]),
          TRUE
        )
        opts <- opts[!same]
        names(opts) <- arg_name(names(opts))
      }
      c(lim, opts)
    },

    #' @field fen FEN of the current position (read-only). Updated by
    #'   `$position()`.
    fen = function(value) {
      if (!missing(value)) read_only("fen")
      private$.fen
    },

    #' @field stm Side to move in the current position, `"w"` or `"b"`
    #'   (read-only).
    stm = function(value) {
      if (!missing(value)) read_only("stm")
      fen_field(private$.fen, 2L)
    }
  ),

  public = list(
    # ---- Lifecycle -------------------------------------------------------

    #' @description
    #' Start the engine, complete the UCI handshake and apply any settings
    #' given. The engine has `getOption("stockfishR.startup_timeout", 30)`
    #' seconds to start.
    #'
    #' Settings are given by name, in snake_case, exactly as in the search
    #' functions such as [analyse()]: search limits (`depth`, `nodes`,
    #' `movetime`, `mate`) and engine options (`multipv`, `threads`,
    #' `hash`, `skill_level`, `uci_showwdl`, ...). They become this
    #' engine's **defaults**: options are set on the engine, and limits are
    #' used by every search that doesn't give its own. Change them later
    #' with `$set_defaults()`; see that method for the rules.
    #'
    #' @param path Path to the engine binary. Defaults to
    #'   [stockfish_path()], which checks `STOCKFISH_PATH` and common
    #'   install locations. Any Stockfish version or Stockfish-based fork
    #'   works; see "Other engines" in [stockfish_path()].
    #' @param ... Other default search limits and engine options by name,
    #'   e.g. `skill_level = 5` or `uci_showwdl = FALSE`. Names are matched
    #'   ignoring case, spaces and underscores; [sf_options()] lists them
    #'   all. A single unnamed list of settings, e.g. a saved configuration
    #'   or the value of `$defaults`, is also accepted.
    #' @param depth,nodes,movetime Default search limits: depth in plies,
    #'   number of positions, or time in milliseconds.
    #' @param multipv,threads,hash Engine options `MultiPV` (lines to
    #'   report), `Threads` and `Hash` (table size in MB).
    #' @return A new `Stockfish` object.
    initialize = function(
      path     = stockfish_path(),
      ...,
      depth    = NULL,
      nodes    = NULL,
      movetime = NULL,
      multipv  = NULL,
      threads  = NULL,
      hash     = NULL
    ) {
      if (is.list(path)) {
        sf_abort(
          "`path` must be a file path. To pass a list of settings, give the path first: ",
          "`Stockfish$new(stockfish_path(), settings)`.",
          class = "stockfishR_bad_argument"
        )
      }
      if (!is.character(path) || length(path) != 1L || is.na(path)) {
        sf_abort("`path` must be a single file path.", class = "stockfishR_bad_argument")
      }
      if (!file.exists(path) || dir.exists(path)) {
        sf_abort("No engine binary at '", path, "'.", class = "stockfishR_no_engine")
      }
      # Named formals first, then `...`, the same order as the wrappers.
      # NULL formals are "not given" and dropped.
      formal <- Filter(
        Negate(is.null),
        list(
          depth    = depth,
          nodes    = nodes,
          movetime = movetime,
          multipv  = multipv,
          threads  = threads,
          hash     = hash
        )
      )
      settings <- c(formal, splice_settings(list(...)))

      private$.path <- normalizePath(path)
      private$start()
      # A bad setting is an error, and shouldn't leave a process running
      tryCatch(
        self$set_defaults(settings),
        error = function(e) {
          self$quit()
          stop(e)
        }
      )
      invisible(self)
    },

    #' @description
    #' Whether the engine process is still running.
    #'
    #' @return `TRUE` or `FALSE`.
    is_alive = function() {
      !is.null(private$proc) && private$proc$is_alive()
    },

    #' @description
    #' Ask the engine to exit, killing it if it hasn't after two seconds.
    #' Safe to call on an engine that has already stopped.
    #'
    #' @return The object, invisibly.
    quit = function() {
      if (self$is_alive()) {
        # write_input() can fail if the pipe closed between the check and
        # the write; we're shutting down anyway, so ignore that.
        try(private$proc$write_input("quit\n"), silent = TRUE)
        private$proc$wait(2000)
        if (private$proc$is_alive()) private$proc$kill()
      }
      invisible(self)
    },

    #' @description
    #' Stop the engine if it is running and start a fresh process from the
    #' same binary, re-applying every option set so far (the engine's
    #' defaults are kept). Use this after the engine has exited. (An illegal
    #' move in `$position()` restarts it by itself: Stockfish 17+ exits on
    #' one.) The position is reset to the starting position.
    #'
    #' @return The object, invisibly.
    restart = function() {
      self$quit()
      values <- private$values   # start() clears these; keep a copy
      private$start()
      for (nm in names(values)) self$set_option(nm, values[[nm]])
      invisible(self)
    },

    # ---- Low-level I/O ---------------------------------------------------

    #' @description
    #' Write one raw UCI command to the engine. With `until`, block until an
    #' output line matches it. This is the escape hatch for anything the
    #' higher-level methods don't cover; prefer them where they exist, since
    #' they keep the object's cached state (`fen`, option values) in step.
    #'
    #' @param cmd Command string, without a trailing newline.
    #' @param until Optional regex. If given, read until a line matches it.
    #' @param timeout Seconds to wait for a match.
    #' @return Every line read up to and including the match, or an empty
    #'   character vector (invisibly) when `until` is `NULL`.
    send = function(cmd, until = NULL, timeout = 60) {
      if (!self$is_alive()) private$died()
      private$proc$write_input(paste0(cmd, "\n"))
      if (is.null(until)) return(invisible(character()))
      private$read_until(until, timeout)
    },

    #' @description
    #' Block until the engine has processed everything sent so far, using the
    #' `isready`/`readyok` handshake.
    #'
    #' @param timeout Seconds to wait for `readyok`.
    #' @return The object, invisibly.
    sync = function(timeout = 30) {
      self$send("isready", until = "^readyok$", timeout = timeout)
      invisible(self)
    },

    #' @description
    #' Run a command that has no end marker of its own (e.g. `"d"`, `"eval"`,
    #' `"compiler"`) and capture what it prints, using `isready` as the
    #' terminator. Not reliable for `go perft`, which can print after
    #' `readyok`; use `$legal_moves()` for that.
    #'
    #' @param cmd Command string.
    #' @param timeout Seconds to wait.
    #' @return The lines the command printed.
    command = function(cmd, timeout = 60) {
      self$send(cmd)
      out <- self$send("isready", until = "^readyok$", timeout = timeout)
      out[-length(out)]   # drop the "readyok" itself
    },

    # ---- Engine options --------------------------------------------------

    #' @description
    #' Set a UCI option, by the engine's own name. The name is matched
    #' case-insensitively against the options the engine advertised at
    #' startup (see the `options` field). The value stays until changed, so
    #' it's the engine's default for that option: `sf$set_option("Hash",
    #' 256)` is the same as `sf$set_defaults(hash = 256)`. This is also how
    #' to press a button option such as `"Clear Hash"`.
    #'
    #' @param name Option name, e.g. `"Threads"` or `"skill level"`.
    #' @param value Value to set. Logicals become `true`/`false`; numbers are
    #'   written without scientific notation. Leave `NULL` for button-type
    #'   options such as `"Clear Hash"`.
    #' @return The object, invisibly, for chaining.
    set_option = function(name, value = NULL) {
      name <- private$option_name(name)
      cmd  <- paste("setoption name", name)
      if (!is.null(value)) cmd <- paste(cmd, "value", uci_value(value))
      self$send(cmd)
      self$sync()
      # Remember what we set, so get_option() can report it and restart()
      # and compare_moves() can restore it. Buttons have no value to keep.
      if (!is.null(value)) private$values[[name]] <- value
      invisible(self)
    },

    #' @description
    #' The current value of a UCI option: the value last set with
    #' `$set_option()`, or else the engine's advertised default. (UCI has no
    #' command to query an option, so this is the object's record.)
    #'
    #' @param name Option name, matched case-insensitively.
    #' @return The value: as set, or the default as a string (converted to
    #'   a number for `spin` options and a logical for `check` options).
    get_option = function(name) {
      name <- private$option_name(name)
      if (!is.null(private$values[[name]])) return(private$values[[name]])
      row <- private$.options[private$.options$name == name, , drop = FALSE]
      switch(
        row$type,
        spin  = as.numeric(row$default),
        check = identical(row$default, "true"),
        row$default
      )
    },

    #' @description
    #' Set or unset this engine's defaults: search limits and engine
    #' options that apply to every search unless the search is given its
    #' own. Works like base R's [options()]: settings are given by name
    #' (or as one unnamed list), `name = NULL` unsets one, and the previous
    #' values are returned invisibly, so `sf$set_defaults(old)` undoes a
    #' change. [sf_options()] does the same for the shared engine.
    #'
    #' **The rule:** an argument to a search (`sf$analyse(depth = 20)`,
    #' `analyse(multipv = 3)`) applies to that search only. Defaults change
    #' only through this method (or [sf_options()], or `$set_option()` for
    #' an option). So after `sf$analyse(movetime = 5000)`, the next
    #' `sf$analyse()` is back to the default.
    #'
    #' **Precedence**, highest first: the search's own arguments, then this
    #' engine's defaults, then (for the functions such as [analyse()], not
    #' the methods) a built-in fallback search limit. A search given any of
    #' `depth`, `nodes`, `movetime` or `mate` uses those *instead of* the
    #' default ones, so a default `movetime` doesn't also cap a `depth`
    #' search; a default `timeout` still applies.
    #'
    #' A default option is set on the engine and left there, so an expensive
    #' option such as `hash` is changed once rather than on every search.
    #' Unsetting it (`hash = NULL`) puts back the engine's own default.
    #'
    #' @param ... Settings as `name = value`, or `name = NULL` to unset one:
    #'   search limits (`depth`, `nodes`, `movetime`, `mate`, `timeout`) and
    #'   any engine option, named as for `$new()`. A single unnamed list
    #'   (as returned by an earlier call, or `$defaults`) is also accepted.
    #' @return The previous values of the settings given, invisibly, as a
    #'   named list (`NULL` for one that wasn't set).
    set_defaults = function(...) {
      args <- splice_settings(list(...))
      if (!length(args)) return(invisible(list()))

      # Resolve names (and check them) as the search functions do. NULLs
      # (unset) are kept: subsetting a list keeps NULL elements.
      split <- split_engine_args(self, args)
      if ("searchmoves" %in% names(split$limits)) {
        sf_abort(
          "`searchmoves` depends on the position, so it can't be a default.",
          class = "stockfishR_bad_argument"
        )
      }
      for (nm in names(split$limits)) check_limit_value(nm, split$limits[[nm]])
      for (nm in names(split$options)) check_option_value(self, nm, split$options[[nm]])

      # Previous values, under the argument names, NULL where not set
      now <- self$defaults
      key <- c(names(split$limits), arg_name(names(split$options)))
      old <- stats::setNames(vector("list", length(key)), key)
      for (k in intersect(key, names(now))) old[k] <- list(now[[k]])

      for (nm in names(split$limits)) private$limits[nm] <- list(split$limits[[nm]])
      private$limits <- Filter(Negate(is.null), private$limits)
      for (nm in names(split$options)) {
        value <- split$options[[nm]] %||% option_default(self, nm)
        self$set_option(nm, value)
      }
      invisible(old)
    },

    # ---- Position --------------------------------------------------------

    #' @description
    #' Clear the hash table and search history (`ucinewgame`). Do this
    #' between unrelated positions if you want results that don't depend on
    #' what was searched before.
    #'
    #' @return The object, invisibly, for chaining.
    new_game = function() {
      self$send("ucinewgame")
      self$sync()
      invisible(self)
    },

    #' @description
    #' Set the position to search: a starting position plus moves played
    #' from it. Afterwards the `fen` and `stm` fields describe the new
    #' position.
    #'
    #' @param fen FEN string, or `NULL` for the standard starting position.
    #' @param moves Moves to play from that position, in SAN, e.g.
    #'   `c("e4", "e5", "Nf3")`, or UCI, e.g. `c("e2e4", "e7e5", "g1f3")`.
    #'   SAN is converted to UCI first (with [san_to_uci()]); the engine
    #'   only understands UCI.
    #' @return The object, invisibly, for chaining.
    position = function(fen = NULL, moves = character()) {
      if (!is.null(fen) && (!is.character(fen) || length(fen) != 1L)) {
        sf_abort("`fen` must be a single string or NULL.", class = "stockfishR_bad_argument")
      }
      moves <- as_uci_moves(moves, fen = fen, engine = self)
      cmd   <- if (is.null(fen)) "position startpos" else paste("position fen", trimws(fen))
      if (length(moves)) cmd <- paste(cmd, "moves", paste(moves, collapse = " "))

      # Our caches describe the old position; drop them before anything can
      # fail, so a failure never leaves them describing the wrong position.
      private$legal <- NULL
      died <- tryCatch(
        {
          self$send(cmd)
          private$read_board()   # updates private$.fen; also acts as the sync
          NULL
        },
        stockfishR_engine_dead = function(e) e
      )
      # Stockfish 17+ exits on an illegal move ("Illegal move: e2e5").
      # Restart it and raise the same error as for older engines, so callers
      # see one behaviour whatever the version.
      if (!is.null(died)) {
        msg <- conditionMessage(died)
        bad <- regmatches(msg, regexpr("(?<=Illegal move: )\\S+", msg, perl = TRUE))
        if (!length(bad)) stop(died)
        self$restart()   # back at the starting position, options re-applied

        # Which occurrence of the move was the bad one? Usually there's only
        # one; otherwise the first whose prefix the engine rejects (rare:
        # e.g. the same UCI move played twice by mistake).
        hits <- which(moves == bad)
        k    <- hits[length(hits)]
        for (h in hits[-length(hits)]) {
          ok <- tryCatch(
            {
              self$position(fen = fen, moves = moves[seq_len(h)])
              TRUE
            },
            stockfishR_illegal_move = function(e) FALSE
          )
          if (!ok) {
            k <- h
            break
          }
        }
        self$position()   # leave it at the start, as documented
        sf_abort(
          "Move ", k, " ('", bad, "') is illegal in this position. ",
          "The engine (which exits on an illegal move) was restarted, at the starting position.",
          class = "stockfishR_illegal_move",
          data  = list(move = bad, index = k)
        )
      }

      # Did every move get applied? Count plies (half-moves) from the start:
      # the engine's FEN should be exactly length(moves) plies later.
      start_ply <- if (is.null(fen)) 0L else fen_ply(fen)
      applied   <- fen_ply(private$.fen) - start_ply
      if (applied != length(moves)) {
        # Old engines stop at the first illegal move and keep the rest of
        # the position; record what was actually applied before erroring.
        bad <- moves[applied + 1L]
        private$pos <- list(fen = fen, moves = moves[seq_len(applied)])
        sf_abort(
          "Move ", applied + 1L, " ('", bad, "') is illegal in this position. ",
          "The engine stopped at the position before it.",
          class = "stockfishR_illegal_move",
          data  = list(move = bad, index = applied + 1L)
        )
      }

      private$pos <- list(fen = fen, moves = moves)
      invisible(self)
    },

    #' @description
    #' Legal moves in the current position, in UCI notation, from the
    #' engine's own move generator (`go perft 1`). Cached until the position
    #' changes.
    #'
    #' @return Character vector of UCI moves (empty at checkmate or
    #'   stalemate).
    legal_moves = function() {
      if (is.null(private$legal)) {
        # perft prints one "<move>: <count>" line per move, then
        # "Nodes searched: <n>". Wait for that final line rather than
        # isready, which the engine may answer before perft has printed.
        out <- self$send("go perft 1", until = "^Nodes searched")
        hit <- grep("^[a-h][1-8][a-h][1-8][qrbn]?:", out, value = TRUE)
        private$legal <- sub(":.*$", "", hit)
      }
      private$legal
    },

    #' @description
    #' Whether the side to move is in check in the current position.
    #'
    #' @return `TRUE` or `FALSE`.
    in_check = function() {
      private$checkers
    },

    # ---- Searching -------------------------------------------------------

    #' @description
    #' Search the current position. At least one limit is required, since an
    #' unlimited search never returns: given here, or else the engine's
    #' default limits (see `$set_defaults()`). If several are given, the
    #' search stops at whichever is reached first. Each must be a positive
    #' whole number: the engine reads 0 as "no limit", so anything else is
    #' an error here rather than a search that never ends. For reproducible
    #' results use `threads = 1` and a `nodes` limit rather than `movetime`.
    #'
    #' Pressing Esc / Ctrl-C during a long search stops the engine cleanly
    #' and raises a `stockfishR_interrupted` error; the engine stays usable.
    #'
    #' In interactive sessions a search that runs for more than a couple of
    #' seconds shows a progress bar, filled in the units of its limit;
    #' see [stockfishR-progress]. `options(stockfishR.progress = FALSE)`
    #' turns it off.
    #'
    #' @param depth Search depth in plies.
    #' @param nodes Number of positions to search.
    #' @param movetime Time to search, in milliseconds.
    #' @param mate Search for a mate in this many moves.
    #' @param searchmoves Optional character vector of UCI moves. If given,
    #'   only these moves are searched at the root. Each must be legal in the
    #'   current position.
    #' @param timeout Seconds R waits for `bestmove` before giving up:
    #'   the engine's default `timeout` if it has one, else 3600.
    #' @param progress Whether to show a progress bar if the search runs
    #'   long (interactive sessions only; see [stockfishR-progress]).
    #'   Defaults to the `stockfishR.progress` option, `TRUE` if unset.
    #' @return An `sf_search` object (see [sf_search]): a list with
    #'   `bestmove`, `ponder` (the expected reply), `final` (one row per
    #'   principal variation, with its first move as `move` in UCI and `san`
    #'   in SAN) and `info` (every scored info line the engine printed).
    go = function(
      depth       = NULL,
      nodes       = NULL,
      movetime    = NULL,
      mate        = NULL,
      searchmoves = NULL,
      timeout     = NULL,
      progress    = getOption("stockfishR.progress", TRUE)
    ) {
      # A bad bound (0, NA, a vector) would reach the engine as "no limit"
      # and the search would never return, so check them first
      check_limit_value("depth", depth)
      check_limit_value("nodes", nodes)
      check_limit_value("movetime", movetime)
      check_limit_value("mate", mate)
      check_limit_value("timeout", timeout)

      # c() drops NULLs, so this keeps only the limits that were given.
      # With none, use the engine's default ones (all of them or none: see
      # set_defaults()).
      limits <- c(depth = depth, nodes = nodes, movetime = movetime, mate = mate)
      if (!length(limits)) {
        limits <- unlist(private$limits[intersect(budget_limits, names(private$limits))])
      }
      if (!length(limits)) {
        sf_abort(
          "Give at least one of `depth`, `nodes`, `movetime` or `mate`, ",
          "or set a default with `$set_defaults()`.",
          class = "stockfishR_bad_argument"
        )
      }
      timeout <- timeout %||% private$limits$timeout %||% go_timeout
      args <- paste(names(limits), vapply(limits, uci_value, ""), collapse = " ")

      if (length(searchmoves)) {
        # Stockfish skips moves that aren't legal and answers
        # `bestmove (none)` if none are, so check here for a clear error
        bad <- setdiff(searchmoves, self$legal_moves())
        if (length(bad)) {
          sf_abort(
            "Not legal in this position: ", paste(bad, collapse = ", "),
            class = "stockfishR_illegal_move",
            data  = list(move = bad)
          )
        }
        # Must come last: Stockfish reads every remaining token as a move
        args <- paste(args, "searchmoves", paste(searchmoves, collapse = " "))
      }

      # If the wait is cut short (user interrupt, or our own timeout), the
      # engine is still searching and will print a `bestmove` later. Stop it
      # and swallow that output now, or it would be read as the answer to
      # the *next* command.
      #
      # In interactive sessions a progress bar follows the engine's info
      # lines (see ?stockfishR-progress). It's fed from the read loop, so
      # the search itself is unaffected; the bar closes when go() returns.
      tick <- NULL
      if (show_progress(progress)) {
        tick <- search_progress(
          limits = as.list(limits),
          fen    = private$.fen,
          legal  = self$legal_moves()   # cached; for the live move's SAN
        )
      }
      out <- tryCatch(
        {
          self$send(paste("go", args))
          private$read_until("^bestmove", timeout = timeout, tick = tick)
        },
        interrupt = function(e) {
          private$abandon_search()
          sf_abort(
            "Search interrupted. The engine was stopped and is ready for use.",
            class = "stockfishR_interrupted"
          )
        },
        stockfishR_timeout = function(e) {
          private$abandon_search()
          stop(e)
        }
      )

      # Parse, then add the score from White's point of view
      info             <- parse_info(out)
      info$stm         <- rep(self$stm, nrow(info))
      info$score_white <- info$score * if (self$stm == "w") 1 else -1

      res <- new_sf_search(out[length(out)], info)
      res <- fill_game_over_wdl(res, self)
      # Each candidate's first move in SAN. This needs the engine (for the
      # legal-move list and check detection), which is why it's done here.
      res$final$san <- uci_to_san(
        uci      = res$final$move,
        fen      = private$pos$fen,
        moves    = private$pos$moves,
        sequence = FALSE,    # each line's first move is an alternative
        engine   = self
      )
      res
    },

    #' @description
    #' Set a position and search it: `$position()` followed by `$go()`.
    #'
    #' Everything given here applies to this search only. Engine options
    #' (e.g. `multipv = 3`, `hash = 256`) are put back to the engine's
    #' defaults when it returns, even on error or interrupt; search limits
    #' not given come from the engine's defaults (see `$set_defaults()`).
    #' Unlike the function [analyse()], the method has no fallback search
    #' limit: with none given and no default, it's an error.
    #'
    #' @param fen,moves The position, as for `$position()`.
    #' @param ... Search limits, passed to `$go()` (`depth`, `nodes`,
    #'   `movetime`, ...), and UCI options for this search only, by name.
    #'   Option names are matched ignoring case, spaces and underscores, so
    #'   `multipv`, `MultiPV` and `skill_level` all work.
    #' @param progress Whether to show a progress bar, as for `$go()`.
    #' @return An `sf_search` object, as from `$go()`.
    analyse = function(
      fen      = NULL,
      moves    = character(),
      ...,
      progress = getOption("stockfishR.progress", TRUE)
    ) {
      args <- split_engine_args(self, list(...))
      local_engine_options(self, args$options)   # restored on return
      self$position(fen = fen, moves = moves)
      do.call(self$go, c(args$limits, list(progress = progress)))
    },

    #' @description
    #' Score a set of candidate moves in one position.
    #'
    #' All candidates are ranked in a single search restricted to them
    #' (`go ... searchmoves`), with `MultiPV` raised to the number of
    #' candidates for that search and restored afterwards. By default the
    #' engine's own best move is found first with an unrestricted search and
    #' added to the candidates, so that `score_gap` is measured against the
    #' best move in the position rather than the best of the candidates.
    #'
    #' @param candidates Character vector of candidate moves, each a
    #'   separate alternative from the position (not a sequence), in SAN,
    #'   e.g. `c("a4", "Nf3", "O-O")`, or UCI, e.g. `c("a2a4", "g1f3")`.
    #'   The two can be mixed: UCI-shaped strings are read as UCI, the rest
    #'   as SAN.
    #' @param fen,moves The position, as for `$position()`: `moves` are the
    #'   moves played to reach it, not the candidates.
    #' @param include_best Whether to add the engine's best move to the
    #'   candidates. Costs one extra search, with the same limits.
    #' @param ... Search limits, passed to `$go()`, and UCI options for this
    #'   call only, as for `$analyse()` (except `MultiPV`, which this method
    #'   sets itself).
    #' @param progress Whether to show a progress bar, as for `$go()`.
    #' @return An `sf_search` object, as from `$go()`, with one row of
    #'   `final` per candidate, best first. `final$requested` is `FALSE` for
    #'   the engine's best move when it wasn't one of the candidates given.
    compare_moves = function(
      candidates,
      fen          = NULL,
      moves        = character(),
      include_best = TRUE,
      ...,
      progress     = getOption("stockfishR.progress", TRUE)
    ) {
      if (!length(candidates)) {
        sf_abort(
          "Give at least one candidate move in `candidates`, e.g. `c(\"Nf3\", \"d4\")`.",
          class = "stockfishR_bad_argument"
        )
      }

      args <- split_engine_args(self, list(...))
      if ("MultiPV" %in% names(args$options)) {
        sf_abort(
          "`$compare_moves()` sets `MultiPV` itself, to the number of candidates.",
          class = "stockfishR_bad_argument"
        )
      }
      local_engine_options(self, args$options)   # restored on return

      self$position(fen = fen, moves = moves)
      uci       <- unique(candidates_to_uci(candidates, engine = self))
      requested <- uci

      if (include_best) {
        best <- do.call(self$go, c(args$limits, list(progress = progress)))$bestmove
        if (identical(best, "(none)")) {
          sf_abort("No legal moves in this position.", class = "stockfishR_illegal_move")
        }
        uci <- union(uci, best)
      }

      # One line per candidate, for this search only: the old MultiPV is
      # restored on return, even if the search errors or is interrupted.
      local_engine_options(self, list(MultiPV = length(uci)))

      res <- do.call(
        self$go,
        c(list(searchmoves = uci), args$limits, list(progress = progress))
      )
      res$final$requested <- res$final$move %in% requested
      res
    },

    # ---- Display ---------------------------------------------------------

    #' @description
    #' Print the current board, FEN and position key (Stockfish's `d`
    #' command).
    #'
    #' @return The object, invisibly.
    board = function() {
      cat(self$command("d"), sep = "\n")
      invisible(self)
    },

    #' @description
    #' Print a short summary: the engine name, whether it's running, its
    #' defaults, and the current position as its FEN and as a text diagram
    #' (drawn by [print_board()]). The engine's path is not shown; it is in
    #' `$path`.
    #'
    #' @param ... Passed to [print_board()]'s print method: `flip`.
    #' @return The object, invisibly.
    print = function(...) {
      state <- if (self$is_alive()) "running" else "stopped"
      cat("<Stockfish> ", private$.id, " (", state, ")\n", sep = "")
      d <- self$defaults
      if (length(d)) cat("  defaults: ", format_settings(d), "\n", sep = "")
      if (!is.null(private$.fen)) {
        cat("  fen:  ", private$.fen, "\n\n", sep = "")
        # Drawn from the stored FEN and check flag only: printing must not
        # send anything to the engine or change its position.
        board <- new_sf_board(private$.fen, check = private$checkers)
        lines <- format(board, ...)
        cat(ifelse(nzchar(lines), paste0("  ", lines), ""), sep = "\n")
      }
      invisible(self)
    }
  ),

  private = list(
    # ---- State -----------------------------------------------------------
    # Backing values for the active bindings above.
    .path    = NULL,
    .id      = NULL,
    .options = NULL,
    .fen     = NULL,

    proc     = NULL,           # the processx process; all I/O via send()
    buffer   = character(),    # lines read past the last match
    pos      = list(fen = NULL, moves = character()),  # as given to position()
    values   = list(),         # option values set, by the engine's name
    limits   = list(),         # default search limits, see set_defaults()
    legal    = NULL,           # cached legal moves; NULL = not computed
    checkers = FALSE,          # side to move in check? (from `d`)

    # ---- Helpers ---------------------------------------------------------

    # Launch the process and do the UCI handshake. Used by initialize() and
    # restart(). Resets all per-process state.
    start = function() {
      timeout <- getOption("stockfishR.startup_timeout", 30)
      private$proc <- processx::process$new(
        private$.path,
        stdin   = "|",
        stdout  = "|",
        stderr  = NULL,    # discard; Stockfish reports errors on stdout
        cleanup = TRUE     # kill the engine if this R session exits
      )
      private$buffer <- character()
      private$values <- list()
      private$legal  <- NULL

      # `uci` makes the engine print its id and options, then `uciok`
      out <- self$send("uci", until = "^uciok$", timeout = timeout)
      private$.id      <- sub("^id name ", "", grep("^id name ", out, value = TRUE))[1]
      private$.options <- parse_options(grep("^option name ", out, value = TRUE))
      warn_option_clashes(private$.options, private$.id)

      # stockfishR's own defaults for a few options (see package_option_defaults).
      # They are recorded as the option's default rather than as a value
      # set, so `$defaults` and sf_options() don't list them, and unsetting
      # one (`uci_showwdl = NULL`) puts back stockfishR's default.
      for (nm in intersect(names(package_option_defaults), private$.options$name)) {
        value <- uci_value(package_option_defaults[[nm]])
        private$.options$default[private$.options$name == nm] <- value
        self$send(paste("setoption name", nm, "value", value))
      }

      self$position()   # start position; also syncs and fills in `fen`
      invisible(self)
    },

    # Resolve an option name case-insensitively to the engine's spelling.
    option_name = function(name) {
      hit <- match(tolower(name), tolower(private$.options$name))
      if (is.na(hit)) {
        sf_abort(
          "Unknown option '", name, "'. Available: ",
          paste(private$.options$name, collapse = ", "),
          class = "stockfishR_unknown_option"
        )
      }
      private$.options$name[hit]
    },

    # Ask the engine to print the board (`d`) and record the FEN and whether
    # the side to move is in check. Doubles as a sync point.
    read_board = function() {
      out <- self$command("d")
      private$.fen <- sub("^Fen: ", "", grep("^Fen: ", out, value = TRUE))[1]
      chk <- grep("^Checkers:", out, value = TRUE)
      private$checkers <- length(chk) > 0 && nzchar(trimws(sub("^Checkers:", "", chk[1])))
      invisible(NULL)
    },

    # Stop a search we've stopped waiting for, and discard its output.
    # If the engine won't stop, kill it: a half-read search would corrupt
    # every later read.
    abandon_search = function() {
      ok <- tryCatch(
        {
          private$proc$write_input("stop\n")
          private$read_until("^bestmove", timeout = 10)
          private$buffer <- character()
          TRUE
        },
        error = function(e) FALSE
      )
      if (!ok && self$is_alive()) private$proc$kill()
      invisible(ok)
    },

    # Read until a line matches `pattern`.
    #
    # Polls in slices of at most one second, so a dead engine, a passed
    # deadline or a user interrupt is noticed promptly. Strips Windows line
    # endings, and keeps any lines read after the match in `buffer`.
    #
    # @param pattern Regex to wait for.
    # @param timeout Seconds before giving up.
    # @param tick    Optional function called with each batch of lines read
    #   (an empty batch when the engine was quiet), to drive a progress
    #   bar. With one, the poll slice is shortened so a time-based bar
    #   moves smoothly.
    # @return Every line read up to and including the match.
    read_until = function(pattern, timeout, tick = NULL) {
      deadline <- Sys.time() + timeout
      out      <- character()
      slice    <- if (is.null(tick)) 1 else 0.25   # seconds per poll
      repeat {
        if (length(private$buffer)) {
          # Leftovers from the previous read come first
          lines          <- private$buffer
          private$buffer <- character()
        } else {
          remaining <- as.numeric(difftime(deadline, Sys.time(), units = "secs"))
          if (remaining <= 0) {
            sf_abort(
              "Timed out after ", timeout, "s waiting for /", pattern, "/.",
              class = "stockfishR_timeout"
            )
          }
          wait_ms <- as.integer(ceiling(min(remaining, slice) * 1000))
          status  <- private$proc$poll_io(wait_ms)[["output"]]
          lines   <- sub("\r$", "", private$proc$read_output_lines())   # CRLF
          if (!is.null(tick)) tick(lines)
          if (!length(lines)) {
            if (identical(status, "closed") || !private$proc$is_alive()) {
              private$died(out)
            }
            next
          }
        }
        hit <- grep(pattern, lines)
        if (length(hit)) {
          k              <- hit[1]
          private$buffer <- lines[-seq_len(k)]
          return(c(out, lines[seq_len(k)]))
        }
        out <- c(out, lines)
      }
    },

    # Raise an error for an engine that has exited, quoting its
    # `CRITICAL ERROR` message if it printed one (Stockfish 17+ does on an
    # illegal move or bad FEN).
    #
    # @param out Lines read so far.
    died = function(out = character()) {
      err <- grep("CRITICAL ERROR|ERROR", out, value = TRUE)
      msg <- if (length(err)) sub("^info string ", "", err[1]) else "The engine has exited."
      sf_abort(
        msg, "\nThe engine has stopped; `$restart()` starts a fresh one.",
        class = "stockfishR_engine_dead"
      )
    },

    # Called by R6 when the object is garbage-collected.
    finalize = function() self$quit()
  )
)

# ---- Small helpers used by the class -------------------------------------

# Error for assigning to a read-only active binding.
read_only <- function(field) {
  sf_abort("`", field, "` is read-only.", class = "stockfishR_read_only")
}

# The k-th space-separated field of a FEN (1 = board, 2 = side to move, ...),
# or NA if the FEN is shorter than that.
fen_field <- function(fen, k) {
  if (is.null(fen)) return(NA_character_)
  f <- strsplit(trimws(fen), " +")[[1]]
  if (length(f) >= k) f[[k]] else NA_character_
}

# Number of plies (half-moves) played before a FEN position, from its
# fullmove number and side to move. Mirrors how Stockfish counts: fullmove 1
# with White to move is ply 0, and a missing or zero fullmove counts as 1.
fen_ply <- function(fen) {
  stm      <- fen_field(fen, 2L)
  fullmove <- suppressWarnings(as.integer(fen_field(fen, 6L)))
  if (is.na(fullmove) || fullmove < 1L) fullmove <- 1L
  2L * (fullmove - 1L) + as.integer(identical(stm, "b"))
}
