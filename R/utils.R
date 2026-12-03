# Small helpers used across the package.

# `a`, or `b` when `a` is NULL. Base R has this from 4.4.0 on; defined here
# for older versions.
`%||%` <- function(a, b) if (is.null(a)) b else a
