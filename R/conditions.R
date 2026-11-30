# Error helpers.
#
# Every error the package raises goes through sf_abort(), which gives it the
# class c(<specific class>, "stockfishR_error", "error", "condition"). Tests
# and calling code can then catch a specific kind of failure, e.g.
#
#   tryCatch(sf$position(moves = "e2e5"), stockfishR_illegal_move = ...)
#
# without matching on message text. The classes are listed in the package
# documentation (?stockfishR).

# Raise a classed error.
#
# @param ...   Pieces of the message, pasted together with no separator.
# @param class Specific class (or classes) for the condition.
# @param data  Optional named list of extra fields stored on the condition,
#   e.g. the offending move, for code that catches it.
sf_abort <- function(..., class = NULL, data = list()) {
  cnd <- structure(
    c(
      list(
        message = paste0(...),
        call    = NULL       # messages are written to stand on their own
      ),
      data
    ),
    class = c(class, "stockfishR_error", "error", "condition")
  )
  stop(cnd)
}
