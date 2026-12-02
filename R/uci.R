# UCI wire format: decoding what the engine prints, encoding what we send.
#
# These are pure functions of text (no engine needed), so they're tested
# directly against sample output in tests/testthat/test-uci.R.

# Columns of the info data frame, with their types. Used both to build an
# empty result and to initialise each parsed line, so the two always agree.
# Counts (nodes, nps, tbhits) are doubles: on long searches they overflow
# R's 32-bit integers.
info_template <- function() {
  list(
    depth      = NA_integer_,     # nominal search depth, in plies
    seldepth   = NA_integer_,     # deepest line actually searched
    multipv    = 1L,              # rank of this line (1 = best)
    score_type = NA_character_,   # "cp" (centipawns) or "mate" (moves)
    score      = NA_real_,        # side to move's point of view
    bound      = NA_character_,   # "lower"/"upper" if the score is a limit
    win        = NA_real_,        # the engine's win/draw/loss probabilities,
    draw       = NA_real_,        #   0 to 1, side to move's view (`wdl`,
    loss       = NA_real_,        #   printed per mille with UCI_ShowWDL)
    nodes      = NA_real_,        # positions searched so far
    nps        = NA_real_,        # nodes per second
    hashfull   = NA_integer_,     # hash table fill, per mille
    tbhits     = NA_real_,        # tablebase hits
    time_ms    = NA_real_,        # search time so far, milliseconds
    pv         = NA_character_    # principal variation, UCI moves
  )
}

# One row per `info ... score ...` line. Lines without a score (`info
# string`, `currmove` progress lines) are dropped.
parse_info <- function(lines) {
  lines <- grep("^info .*\\bscore\\b", lines, value = TRUE)
  if (!length(lines)) {
    # Zero-row data frame with the right column types
    return(as.data.frame(lapply(info_template(), function(x) x[0]), stringsAsFactors = FALSE))
  }
  rows <- lapply(lines, parse_info_line)
  # Bind column-wise: much faster than rbind()-ing one data frame per line
  cols <- lapply(
    self_named(names(rows[[1]])),
    function(nm) unlist(lapply(rows, `[[`, nm), use.names = FALSE)
  )
  as.data.frame(cols, stringsAsFactors = FALSE)
}

# Parse one info line into a named list matching info_template().
parse_info_line <- function(line) {
  tok <- strsplit(line, " ", fixed = TRUE)[[1]]
  tok <- tok[nzchar(tok)][-1]   # drop empty tokens and the leading "info"
  n   <- length(tok)
  r   <- info_template()

  # Simple `key value` pairs: UCI key -> our column name
  num_keys <- c(
    depth    = "depth",
    seldepth = "seldepth",
    multipv  = "multipv",
    nodes    = "nodes",
    nps      = "nps",
    hashfull = "hashfull",
    tbhits   = "tbhits",
    time     = "time_ms"
  )

  # Walk the tokens left to right. Keys we don't know (e.g. `currmove`,
  # `upperbound` on its own) are skipped one token at a time.
  i <- 1L
  while (i <= n) {
    key <- tok[i]
    if (key == "score") {
      # `score cp 34` or `score mate -3`, optionally followed by a bound
      r$score_type <- tok[i + 1L]
      r$score      <- as.numeric(tok[i + 2L])
      i            <- i + 3L
      if (i <= n && tok[i] %in% c("lowerbound", "upperbound")) {
        r$bound <- sub("bound$", "", tok[i])
        i       <- i + 1L
      }
    } else if (key == "wdl") {
      # `wdl 120 850 30`: per mille, so divide by 1000 for probabilities
      w      <- as.numeric(tok[i + 1:3]) / 1000
      r$win  <- w[1]
      r$draw <- w[2]
      r$loss <- w[3]
      i      <- i + 4L
    } else if (key == "pv") {
      # The principal variation runs to the end of the line
      if (i < n) r$pv <- paste(tok[(i + 1L):n], collapse = " ")
      i <- n + 1L
    } else if (key %in% names(num_keys)) {
      r[[num_keys[[key]]]] <- as.numeric(tok[i + 1L])
      i                    <- i + 2L
    } else {
      i <- i + 1L
    }
  }

  # as.numeric() above turned the integer columns into doubles; restore them
  for (k in c("depth", "seldepth", "multipv", "hashfull")) r[[k]] <- as.integer(r[[k]])
  r
}

# The engine's `option name ... type ...` lines, as a data frame.
#
# The grammar is `option name <name> type <type> [default <x>] [min <x>]
# [max <x>] [var <x>]*`. Names can contain spaces (e.g. "Clear Hash"), so
# the name is matched lazily up to " type ".
parse_options <- function(lines) {
  rx <- paste0(
    "^option name (.+?) type (\\S+)",
    "(?: default ?(.*?))?(?: min (-?\\d+))?(?: max (-?\\d+))?((?: var \\S+)*)$"
  )
  m <- regmatches(lines, regexec(rx, lines, perl = TRUE))
  m <- m[lengths(m) > 0]
  vars <- vapply(m, `[`, "", 7)
  vars <- gsub("^ var |^$", "", vars)
  data.frame(
    name    = vapply(m, `[`, "", 2),
    type    = vapply(m, `[`, "", 3),
    default = vapply(m, `[`, "", 4),
    min     = suppressWarnings(as.numeric(vapply(m, `[`, "", 5))),
    max     = suppressWarnings(as.numeric(vapply(m, `[`, "", 6))),
    vars    = gsub(" var ", "|", vars, fixed = TRUE),
    stringsAsFactors = FALSE
  )
}

# Format an R value as UCI expects it: TRUE -> "true", 1e6 -> "1000000".
uci_value <- function(x) {
  if (length(x) != 1L) {
    sf_abort("UCI values must be length 1.", class = "stockfishR_bad_argument")
  }
  if (is.logical(x)) return(tolower(as.character(x)))
  if (is.numeric(x)) return(format(x, scientific = FALSE, trim = TRUE))
  as.character(x)
}

# A vector named by its own values: c(a = "a", b = "b"). Lets lapply()
# return a named list.
self_named <- function(x) {
  names(x) <- x
  x
}
