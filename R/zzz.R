# Package hooks.

# On library(stockfishR), say so if no engine can be found, so that the
# first thing a new user learns is how to get one, rather than an error at
# their first search. packageStartupMessage() rather than warning(): it is
# the R convention for attach-time notes, and suppressPackageStartupMessages()
# silences it. Only attach does this; loading the namespace (stockfishR::fn,
# or as a dependency) stays quiet.
.onAttach <- function(libname, pkgname) {
  msg <- startup_message()
  if (!is.null(msg)) packageStartupMessage(msg)
}

# The startup note, or NULL when an engine is found. A separate function so
# the tests can check it without attaching the package.
startup_message <- function() {
  # stockfish_path() errors (rather than returning NA) when the
  # stockfishR.path option or STOCKFISH_PATH points at a missing file; pass
  # that on as the note, since it's just as much in the way.
  path <- tryCatch(
    stockfish_path(required = FALSE),
    stockfishR_no_engine = function(e) conditionMessage(e)
  )
  if (!is.na(path) && file.exists(path)) return(NULL)

  paste0(
    if (!is.na(path)) paste0(path, "\n") else "No Stockfish engine found.\n",
    "Run install_stockfish() to download the latest official build from the\n",
    "Stockfish project's GitHub releases, or see ?stockfish_path to use an\n",
    "engine you already have."
  )
}
