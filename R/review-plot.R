# Evaluation graph for a game review: the engine's evaluation after every
# ply, as a bar chart.
#
# ggplot2 is only suggested, so the plot checks for it first (need_ggplot2())
# and calls it with `ggplot2::`.

#' Plot a game review
#'
#' The engine's evaluation after every ply, from White's point of view, as a
#' bar chart: bars above the axis (White better) are white with a black
#' border, bars below it (Black better) are black with a white border.
#' Evaluations are in pawns (centipawns / 100), clipped to `±cap` so that one
#' lopsided position doesn't flatten the rest of the game; forced mates are
#' drawn at the cap. Needs the \pkg{ggplot2} package.
#'
#' Nothing is marked as a mistake or blunder: those depend on thresholds
#' that are a choice, not engine output. [summary()][summary.sf_review] and
#' the `class` column of the review have them.
#'
#' @param x An `sf_review` from [analyse_game()].
#' @param cap Largest evaluation drawn, in pawns. Larger ones, and mates,
#'   are drawn at `±cap`.
#' @param ... Not used.
#' @return A ggplot object. At the console it draws itself; in a script, use
#'   `print()`, or add to it like any ggplot (`+ ggplot2::theme_bw()`) and
#'   save it with [ggplot2::ggsave()].
#' @export
#' @examples
#' if (!is.na(stockfish_path(required = FALSE)) && requireNamespace("ggplot2", quietly = TRUE)) {
#'   pgn <- system.file("extdata", "opera-game.pgn", package = "stockfishR")
#'   rv  <- analyse_game(pgn, depth = 8)
#'   plot(rv)
#' }
plot.sf_review <- function(x, cap = 10, ...) {
  need_ggplot2()
  if (!is.numeric(cap) || length(cap) != 1L || is.na(cap) || cap <= 0) {
    sf_abort("`cap` must be one positive number (pawns).", class = "stockfishR_bad_argument")
  }
  bars <- review_bars(x, cap)

  h     <- attr(x, "headers")
  title <- if (all(c("White", "Black") %in% names(h))) {
    paste(h[["White"]], "vs", h[["Black"]])
  } else {
    "Game review"
  }
  # e.g. "Stockfish 17.1, depth 18": what produced the numbers
  lim     <- attr(x, "limits")
  caption <- paste(
    c(
      attr(x, "engine"),
      if (length(lim)) paste(names(lim), vapply(lim, format, "", scientific = FALSE))
    ),
    collapse = ", "
  )

  ggplot2::ggplot(bars, ggplot2::aes(.data$ply, .data$eval)) +
    ggplot2::geom_col(
      ggplot2::aes(fill = .data$white, colour = .data$white),
      width     = 1,
      linewidth = 0.3
    ) +
    ggplot2::geom_hline(yintercept = 0, colour = "#8a8a86", linewidth = 0.4) +
    # White better: white bar, black border. Black better: the reverse.
    ggplot2::scale_fill_manual(values = c(`TRUE` = "white", `FALSE` = "black"), guide = "none") +
    ggplot2::scale_colour_manual(values = c(`TRUE` = "black", `FALSE` = "white"), guide = "none") +
    ggplot2::scale_x_continuous(name = "Ply", expand = c(0, 0.5)) +
    ggplot2::scale_y_continuous(
      name   = "Evaluation (pawns, White's view)",
      limits = c(-cap, cap),
      expand = c(0, 0)
    ) +
    ggplot2::labs(title = title, caption = if (nzchar(caption)) caption) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      panel.background    = ggplot2::element_rect(fill = "#d9d9d6", colour = NA),
      panel.grid.minor    = ggplot2::element_blank(),
      panel.grid.major.x  = ggplot2::element_blank(),
      plot.title.position = "plot"
    )
}

# One row per ply of a review: the evaluation after the move, in pawns from
# White's point of view, clipped to [-cap, cap], with mates at the cap.
# A pure function of the review, so it's tested without ggplot2.
review_bars <- function(review, cap) {
  r    <- as.data.frame(unclass(review), stringsAsFactors = FALSE)
  eval <- pmin(pmax(r$eval, -cap), cap)

  # A mate score's sign says who mates. Mate 0 (the move just played mated)
  # has no sign: the mover won.
  mate      <- !is.na(r$mate)
  winner_w  <- ifelse(r$mate == 0, r$side == "w", r$mate > 0)
  eval[mate] <- ifelse(winner_w[mate], cap, -cap)

  data.frame(
    ply              = r$ply,
    eval             = eval,
    white            = eval >= 0,
    stringsAsFactors = FALSE
  )
}

# Error unless ggplot2 is installed.
need_ggplot2 <- function() {
  if (!has_package("ggplot2")) {
    sf_abort(
      "Plotting needs the ggplot2 package: install.packages(\"ggplot2\").",
      class = "stockfishR_missing_package"
    )
  }
  invisible(TRUE)
}

# Whether a suggested package is installed. A function of its own so tests
# can pretend it isn't.
has_package <- function(pkg) requireNamespace(pkg, quietly = TRUE)
