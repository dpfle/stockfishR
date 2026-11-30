# Evaluation graph for a game review: White's Win% over the game, with
# inaccuracies, mistakes and blunders marked.
#
# ggplot2 is only suggested, so every plotting function checks for it first
# (need_ggplot2()) and calls it with `ggplot2::`.

#' Plot a game review
#'
#' White's Win% in every position, drawn as a gapless bar per ply: the light
#' part of each bar is White's share, the dark part Black's. Each bar holds
#' its value until the next move, so swings show as jumps rather than
#' slopes. Inaccuracies, mistakes and blunders are marked, each with its own
#' colour and shape. Needs the \pkg{ggplot2} package.
#'
#' @param review An `sf_review` from [analyse_game()].
#' @param marks Move classes to mark on the bars.
#' @return A ggplot object.
#' @export
#' @examples
#' if (!is.na(stockfish_path(required = FALSE)) && requireNamespace("ggplot2", quietly = TRUE)) {
#'   pgn <- system.file("extdata", "opera-game.pgn", package = "stockfishR")
#'   plot_review(analyse_game(pgn, depth = 8))
#' }
plot_review <- function(review, marks = c("inaccuracy", "mistake", "blunder")) {
  need_ggplot2()
  marks <- match.arg(marks, setdiff(move_classes, "best"), several.ok = TRUE)
  r     <- as.data.frame(unclass(review), stringsAsFactors = FALSE)

  # One bar per position: the start, then after each ply. A bar is half a
  # move wide, centred on its x (so White's 12th move sits at 12, Black's
  # at 12.5).
  pts <- data.frame(x = c(0, r$ply / 2), wp = c(r$wp_before[1], r$wp_after))

  # White's share as one stepped polygon: separate rectangles would leave
  # antialiasing seams between neighbouring bars.
  edges <- as.vector(rbind(pts$x - 0.25, pts$x + 0.25))
  steps <- data.frame(
    x = c(edges[1], edges, edges[length(edges)]),
    y = c(0, rep(pts$wp, each = 2), 0)
  )

  flagged       <- r[r$class %in% marks, , drop = FALSE]
  flagged$x     <- flagged$ply / 2
  flagged$class <- factor(flagged$class, levels = marks)

  # Status colours (warning / serious / critical); shapes carry the class
  # too, so the marks read without colour
  cols   <- c(inaccuracy = "#fab219", mistake = "#ec835a", blunder = "#d03b3b")
  shapes <- c(inaccuracy = 24, mistake = 22, blunder = 21)
  cols   <- c(cols, excellent = "#9ccc65", good = "#c5e1a5")[marks]
  shapes <- c(shapes, excellent = 23, good = 25)[marks]

  h     <- attr(review, "headers")
  title <- if (all(c("White", "Black") %in% names(h))) {
    paste(h[["White"]], "vs", h[["Black"]])
  } else {
    "Game review"
  }
  acc <- game_accuracy(review)

  ggplot2::ggplot(pts, ggplot2::aes(.data$x, .data$wp)) +
    ggplot2::annotate(
      "rect",
      xmin = -0.25,
      xmax = max(pts$x) + 0.25,
      ymin = 0,
      ymax = 100,
      fill = "#3a3a38"
    ) +
    ggplot2::geom_polygon(
      data    = steps,
      mapping = ggplot2::aes(.data$x, .data$y),
      fill    = "#f4f3ef",
      colour  = NA
    ) +
    ggplot2::geom_hline(
      yintercept = 50,
      colour     = "#8a8a86",
      linewidth  = 0.4,
      linetype   = "dashed"
    ) +
    ggplot2::geom_point(
      data    = flagged,
      mapping = ggplot2::aes(.data$x, .data$wp_after, fill = .data$class, shape = .data$class),
      colour  = "#fcfcfb",
      stroke  = 0.8,
      size    = 3
    ) +
    ggplot2::scale_fill_manual(values = cols, drop = FALSE, name = NULL) +
    ggplot2::scale_shape_manual(values = shapes, drop = FALSE, name = NULL) +
    ggplot2::scale_x_continuous(expand = c(0, 0), name = "Move") +
    ggplot2::scale_y_continuous(
      limits = c(0, 100),
      breaks = c(0, 25, 50, 75, 100),
      expand = c(0, 0),
      name   = "White win %"
    ) +
    ggplot2::labs(
      title    = title,
      subtitle = sprintf("Accuracy: White %.1f%%, Black %.1f%%", acc[1], acc[2])
    ) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      panel.grid           = ggplot2::element_blank(),
      legend.position      = "top",
      legend.justification = "left",
      plot.title.position  = "plot"
    )
}

#' @rdname plot_review
#' @param x An `sf_review`.
#' @param ... Passed to `plot_review()`.
#' @export
plot.sf_review <- function(x, ...) {
  print(plot_review(x, ...))
  invisible(x)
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
