# Heatmap of every legal move's score over a game, with the played move
# marked. Draws the output of analyse_move_scores().
#
# Ported from the dev/heatmap prototype. The drawing is unchanged; what
# changed is the input (a tidy data frame rather than a list per ply), and
# two custom geoms are now built on first use (ggplot2 is only suggested,
# so the package can't create ggproto objects when it is built).

#' Heatmap of every legal move's score
#'
#' @description
#' One column per ply. Within each column the legal moves are stacked best
#' (top) to worst (bottom), each taking an equal share of the height, so a
#' position with 20 moves is as tall as one with 60. Fill shows each move's
#' score from the mover's point of view, and a thin bar marks the move
#' played (white for White's moves, black for Black's). White's and Black's
#' moves get a panel each. Needs the \pkg{ggplot2} package; if
#' \pkg{ggtext} is installed, the subtitle shows rating changes in colour.
#'
#' Moves with a mate score sit outside the colour scale: a move that forces
#' mate is solid green, one that allows a forced mate solid red, with their
#' own legend. With `fill = "loss"`, a non-mating move in a position where
#' mate was available counts as the maximum loss.
#'
#' @param x An `sf_move_scores` data frame from [analyse_move_scores()].
#' @param fill What the tile colour shows:
#'   * `"loss"` (the default): centipawns lost against the position's best
#'     move, linear from 0 to `clamp`, with larger losses as one solid band.
#'     Shows each position's spread even when the game is decided.
#'   * `"loss_q"`: the same loss, shaded by its quantile among all losses in
#'     the game, so each shade covers an equal share of tiles.
#'   * `"win"`: the mover's Win% after the move, 0 to 100 (see
#'     [win_pct()]).
#'   * `"cp"`: the score in centipawns, clamped to \eqn{\pm}`clamp`.
#' @param side `"both"`, `"w"` or `"b"`: which mover's plies to draw.
#' @param order `"rank"` stacks moves evenly by the engine's ranking;
#'   `"percentile"` places moves with equal scores at the same height (their
#'   mid-rank).
#' @param clamp Centipawn cap for `fill = "loss"` and `fill = "cp"`.
#'   Defaults to 300.
#' @param bar_height,bar_border,bar_opacity Height and border width of the
#'   played-move bars, in points, and their opacity (0-1). The border is
#'   drawn inside the bar, so bars are exactly as wide as their column.
#' @param neg_colour,neg_border Colour and width (points) of the outline
#'   around each column's losing region: the moves that leave the mover at
#'   0.00 or worse. `neg_colour = NULL` leaves it out.
#' @param move_labels Print the move played (SAN) under each column, in
#'   small diagonal text.
#' @param label_size,label_colour Size (ggplot mm units, as in
#'   [ggplot2::geom_text()]) and colour of the move labels.
#' @param caption Add a caption with the engine name, search limits and
#'   median nodes per position.
#' @param title Add a title (event, start time), the game id at the top
#'   right, a subtitle (players, ratings, result, opening) from the PGN
#'   tags, and each player's name on their panel strip. Parts whose tags
#'   are missing are left out.
#' @param tz Time zone for the start time in the title (`""` = this
#'   computer's zone).
#' @return A ggplot object.
#' @seealso [plot_filename()] for a file name built from the game's tags.
#' @export
#' @examples
#' if (!is.na(stockfish_path(required = FALSE)) && requireNamespace("ggplot2", quietly = TRUE)) {
#'   pgn <- system.file("extdata", "opera-game.pgn", package = "stockfishR")
#'   ms  <- analyse_move_scores(pgn, depth = 6)
#'   plot_move_heatmap(ms)
#'   plot_move_heatmap(ms, fill = "win", side = "w")
#' }
plot_move_heatmap <- function(
  x,
  fill         = c("loss", "loss_q", "win", "cp"),
  side         = c("both", "w", "b"),
  order        = c("rank", "percentile"),
  clamp        = 300,
  bar_height   = 3.5,
  bar_border   = 0.6,
  bar_opacity  = 0.7,
  neg_colour   = "orchid1",
  neg_border   = 1,
  move_labels  = TRUE,
  label_size   = 2.1,
  label_colour = "grey60",
  caption      = TRUE,
  title        = TRUE,
  tz           = ""
) {
  need_ggplot2()
  if (!inherits(x, "sf_move_scores")) {
    sf_abort(
      "`x` must be the output of analyse_move_scores().",
      class = "stockfishR_bad_argument"
    )
  }
  fill  <- match.arg(fill)
  side  <- match.arg(side)
  order <- match.arg(order)
  if (!nrow(x)) sf_abort("`x` has no moves to plot.", class = "stockfishR_bad_argument")

  geoms <- heatmap_geoms()
  tiles <- heatmap_tiles(x, fill = fill, order = order, clamp = clamp)
  if (side != "both") tiles <- tiles[tiles$side == side, , drop = FALSE]
  tiles$side <- factor(tiles$side, c("w", "b"), c("White to move", "Black to move"))

  if (fill == "loss_q") {
    # Empirical CDF of the cp losses. Fitted on positions without a forced
    # mate, whose mate-scale losses would otherwise pile up at the top.
    has_mate <- stats::ave(tiles$mate %in% "Forces mate", tiles$ply, FUN = any)
    ok       <- is.na(tiles$mate) & !has_mate
    if (!any(ok)) ok <- is.na(tiles$mate)
    vals        <- tiles$value[ok]
    if (!length(vals)) vals <- 0   # every tile is a mate: nothing to shade
    Fn          <- stats::ecdf(vals)
    q_probs     <- c(0, 0.25, 0.5, 0.75, 0.9, 1)
    q_cp        <- stats::quantile(vals, q_probs, names = FALSE)
    tiles$value <- Fn(tiles$value)
  }
  mates <- tiles[!is.na(tiles$mate), , drop = FALSE]
  tiles$value[!is.na(tiles$mate)] <- NA

  # Losses above the cap go in a separate band on top of the gradient: the
  # scale runs to 1.25 * clamp, with a hard colour step at clamp, and every
  # over-cap tile sits in the middle of that band
  if (fill == "loss") {
    tiles$value[!is.na(tiles$value) & tiles$value > clamp] <- 1.125 * clamp
  }

  # Played-move bar position: rank k of n sits at fraction (n - k)/(n - 1)
  # up its own tile, so the best move is flush with the top of the column
  # and the worst flush with the bottom (a forced choice of two reads as top
  # vs bottom, not 75% vs 25%). `vj` aligns the bar the same way, keeping
  # it inside its tile.
  tiles$n_in_col <- stats::ave(tiles$ymin, tiles$ply, FUN = length)
  tiles$k_in_col <- round((1 - tiles$ymax) * tiles$n_in_col) + 1
  dots           <- tiles[tiles$played, , drop = FALSE]
  dots$vj        <- ifelse(
    dots$n_in_col > 1,
    (dots$n_in_col - dots$k_in_col) / (dots$n_in_col - 1),
    0.5
  )
  dots$y <- dots$ymin + dots$vj * (dots$ymax - dots$ymin)

  # Move labels under each column: diagonal, starting just below the column
  # and running down to the right. `lab_pt` is the vertical room they need
  # (longest label at ~0.5 em per character plus most of a line height,
  # projected onto the diagonal, plus a small gap); it is added between the
  # panels and above the x-axis numbers.
  move_labs <- dots[!is.na(dots$played_san), c("move_no", "side", "played_san"), drop = FALSE]
  lab_pt    <- if (move_labels && nrow(move_labs)) {
    fs <- label_size * ggplot2::.pt
    (max(nchar(move_labs$played_san)) * 0.5 * fs + 0.6 * fs) * sin(pi / 4) + 3
  } else {
    0
  }

  # Losing region: the moves at 0.00 or worse for the mover, outlined as one
  # box per column (from the bottom up to the last such move). No box where
  # every move keeps a positive eval.
  neg <- do.call(rbind, lapply(split(tiles, tiles$ply), function(t) {
    bad <- t$cp_raw <= 0
    if (!any(bad)) return(NULL)
    data.frame(
      ply     = t$ply[1],
      move_no = t$move_no[1],
      side    = t$side[1],
      ymin    = min(t$ymin[bad]),
      ymax    = max(t$ymax[bad])
    )
  }))
  if (is.null(neg_colour) || is.null(neg)) {
    neg <- data.frame(
      ply     = integer(),
      move_no = numeric(),
      side    = factor(levels = levels(tiles$side)),
      ymin    = numeric(),
      ymax    = numeric()
    )
  }

  scale <- heatmap_fill_scale(fill, clamp, if (fill == "loss_q") list(p = q_probs, cp = q_cp))
  mate_cols <- c("Forces mate" = "#41ab5d", "Allows mate" = "#d7301f")
  mate_labs <- c("Forces", "Concedes")

  # Played-move bars: side is mapped to `alpha` (two nearly equal values) so
  # the legend gets one key per side, and the fill colour is picked from the
  # alpha value after scaling. See geom_played_bar for the drawing.
  neg_label <- "Eval \u2264 0.00 for mover"
  bar_alpha <- c("White to move" = bar_opacity, "Black to move" = bar_opacity + 0.001)

  # One key per side, labelled with the player's name when the PGN has it
  # (with `title = TRUE`), otherwise "White" / "Black"
  played_labs <- c("White", "Black")
  if (title) {
    nm          <- c(pgn_tag(x, "White"), pgn_tag(x, "Black"))
    played_labs <- ifelse(is.na(nm), played_labs, nm)
  }
  played_guide <- if (ggplot2_at_least("3.5.0")) {
    ggplot2::guide_legend(
      order = 4,
      ncol  = 1,
      theme = ggplot2::theme(
        legend.title.position = "top",
        legend.key.width      = grid::unit(0.9, "cm")
      )
    )
  } else {
    ggplot2::guide_legend(
      order          = 4,
      ncol           = 1,
      title.position = "top",
      keywidth       = grid::unit(0.9, "cm")
    )
  }

  ggplot2::ggplot(tiles) +
    ggplot2::geom_rect(ggplot2::aes(
      xmin = .data$move_no - 0.45,
      xmax = .data$move_no + 0.45,
      ymin = .data$ymin,
      ymax = .data$ymax,
      fill = .data$value
    )) +
    # Mate tiles: mapped to `colour` (fill copied from it after scaling), so
    # they get their own legend outside the fill gradient
    ggplot2::geom_rect(
      data    = mates,
      mapping = ggplot2::aes(
        xmin   = .data$move_no - 0.45,
        xmax   = .data$move_no + 0.45,
        ymin   = .data$ymin,
        ymax   = .data$ymax,
        colour = .data$mate,
        fill   = ggplot2::after_scale(colour)
      ),
      linewidth = 0
    ) +
    # Losing-region outline, under the played-move bars
    ggplot2::layer(
      geom        = geoms$inset_box,
      stat        = "identity",
      position    = "identity",
      data        = neg,
      inherit.aes = FALSE,
      show.legend = if (!is.null(neg_colour) && nrow(neg) > 0) NA else FALSE,
      mapping     = ggplot2::aes(
        xmin     = .data$move_no - 0.45,
        xmax     = .data$move_no + 0.45,
        ymin     = .data$ymin,
        ymax     = .data$ymax,
        linetype = neg_label
      ),
      params = list(colour = neg_colour %||% NA, border = neg_border)
    ) +
    # Played move: a thin bar exactly as wide as the tile, slightly
    # transparent; White's is white with a black border, Black's black with
    # a white border
    ggplot2::layer(
      geom        = geoms$played_bar,
      stat        = "identity",
      position    = "identity",
      data        = dots,
      inherit.aes = FALSE,
      show.legend = NA,
      mapping     = ggplot2::aes(
        xmin   = .data$move_no - 0.45,
        xmax   = .data$move_no + 0.45,
        y      = .data$y,
        vj     = .data$vj,
        alpha  = .data$side,
        fill   = ggplot2::after_scale(ifelse(alpha > bar_opacity + 0.0005, "black", "white")),
        colour = ggplot2::after_scale(ifelse(alpha > bar_opacity + 0.0005, "white", "black"))
      ),
      params = list(height = bar_height, border = bar_border)
    ) +
    # Move played, under each column (top-left to bottom-right)
    (if (move_labels && nrow(move_labs)) {
      ggplot2::geom_text(
        data        = move_labs,
        inherit.aes = FALSE,
        mapping     = ggplot2::aes(x = .data$move_no, y = 0, label = .data$played_san),
        angle       = -45,
        hjust       = 0,
        vjust       = 0.5,
        nudge_y     = -0.02,
        size        = label_size,
        colour      = label_colour
      )
    }) +
    ggplot2::coord_cartesian(clip = "off") +
    scale +
    # The mate and losing-region scales are only added when there is
    # something to show: ggplot2 >= 4 warns about a manual scale whose
    # values match none of the data
    (if (nrow(mates)) {
      ggplot2::scale_colour_manual(
        values = mate_cols,
        breaks = names(mate_cols),
        labels = mate_labs,
        name   = expression("Mate-in-" * italic(n)),
        guide  = ggplot2::guide_legend(order = 3)
      )
    }) +
    ggplot2::scale_alpha_manual(
      values = bar_alpha,
      name   = "Move Played By",
      breaks = names(bar_alpha),
      labels = played_labs,
      guide  = played_guide
    ) +
    (if (nrow(neg)) {
      ggplot2::scale_linetype_manual(
        values = stats::setNames("solid", neg_label),
        name   = NULL,
        guide  = ggplot2::guide_legend(order = 5)
      )
    }) +
    ggplot2::scale_y_continuous(
      breaks = c(0, 0.5, 1),
      labels = c("Worst", "Median", "Best"),
      expand = c(0, 0)
    ) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(add = 0.15)) +
    ggplot2::facet_wrap(
      ~side,
      ncol     = 1,
      labeller = ggplot2::as_labeller(strip_labels(x, title))
    ) +
    ggplot2::labs(
      x        = NULL,
      y        = "Legal moves, ordered by score",
      title    = if (title) game_title(x, tz),
      subtitle = if (title) game_subtitle(x),
      tag      = if (title) game_id(x),
      caption  = if (caption) engine_caption(x)
    ) +
    ggplot2::theme_minimal(base_size = 11) +
    id_tag_theme() +
    ggplot2::theme(
      panel.grid            = ggplot2::element_blank(),
      plot.title            = ggplot2::element_text(face = "bold"),
      # room for the move labels: between the panels, and above the move
      # numbers on the bottom axis
      panel.spacing.y       = grid::unit(5.5 + lab_pt, "pt"),
      axis.text.x           = ggplot2::element_text(margin = ggplot2::margin(t = 2.2 + lab_pt)),
      plot.subtitle         = subtitle_element(colour = "grey30", lineheight = 1.15),
      legend.title          = ggplot2::element_text(hjust = 0.5),
      axis.text.y           = ggplot2::element_text(margin = ggplot2::margin(r = 2)),
      # caption right-aligned to the whole plot (under the legends)
      plot.caption.position = "plot",
      plot.caption          = ggplot2::element_text(
        size   = 7.5,
        colour = "grey55",
        hjust  = 1,
        vjust  = 1,
        margin = ggplot2::margin(t = 4, r = 20)
      )
    )
}

#' A file name for a game's plot
#'
#' Builds `"<prefix><YYYYMMDDHHMM><sep><gameid>.<ext>"` from a game's PGN
#' tags, so files sort by when the game was played. The start time comes
#' from `UTCDate` + `UTCTime` (else `Date`), and the id from `GameId` (else
#' the last piece of `Site`). A part whose tags are missing is left out;
#' with neither, the current time keeps the name unique.
#'
#' @param x An object with a `headers` attribute (from
#'   [analyse_move_scores()] or [analyse_game()]), or a named character
#'   vector of PGN tags.
#' @param dir Directory for the file.
#' @param prefix,sep,ext File name prefix, separator between the date and
#'   the id, and extension.
#' @return A file path.
#' @export
#' @examples
#' tags <- c(UTCDate = "1858.11.02", UTCTime = "20:00:00", Site = "https://example.org/abc123")
#' plot_filename(tags)
plot_filename <- function(x, dir = ".", prefix = "heatmap", sep = "", ext = "png") {
  if (is.character(x) && !is.null(names(x))) x <- structure(list(), headers = x)

  stamp <- if (!is.na(pgn_tag(x, "UTCDate"))) {
    ut <- pgn_tag(x, "UTCTime")
    if (is.na(ut)) ut <- "00:00:00"
    as.POSIXct(paste(pgn_tag(x, "UTCDate"), ut), format = "%Y.%m.%d %H:%M:%S", tz = "UTC")
  } else if (!is.na(pgn_tag(x, "Date"))) {
    as.POSIXct(pgn_tag(x, "Date"), format = "%Y.%m.%d", tz = "UTC")
  } else {
    NA
  }
  date_part <- if (!is.na(stamp)) format(stamp, "%Y%m%d%H%M", tz = "UTC") else NA

  id <- game_id(x) %||% NA_character_
  if (!is.na(id)) id <- gsub("[^A-Za-z0-9_-]", "", id)
  if (!is.na(id) && !nzchar(id)) id <- NA

  parts <- c(date_part, id)
  parts <- parts[!is.na(parts)]
  if (!length(parts)) parts <- format(Sys.time(), "%Y%m%d%H%M%S")
  file.path(dir, paste0(prefix, paste(parts, collapse = sep), ".", ext))
}

# ---- Tiles and scales ----------------------------------------------------

# One row per tile (legal move) with its place in the column and its fill
# value. `ymin`/`ymax` stack the column's moves from best (top) to worst.
heatmap_tiles <- function(x, fill, order, clamp) {
  x     <- as.data.frame(unclass(x), stringsAsFactors = FALSE)
  plies <- split(x, x$ply)
  do.call(rbind, lapply(plies, function(m) {
    m  <- m[order(m$rank), , drop = FALSE]
    cp <- score_to_cp(m$score, m$score_type)
    n  <- nrow(m)
    k  <- seq_len(n)   # engine order, best first
    if (order == "percentile") {
      # mid-rank among ties, so equal scores share a height
      k <- vapply(cp, function(v) sum(cp > v) + (sum(cp == v) + 1) / 2, 0)
    }
    played_san <- m$san[m$played]
    data.frame(
      ply              = m$ply[1],
      move_no          = m$move_no[1],
      side             = m$side[1],
      ymin             = 1 - k / n,
      ymax             = 1 - (k - 1) / n,   # top = best
      value            = switch(
        fill,
        loss_q = max(cp) - cp,              # mapped to quantiles later
        loss   = max(cp) - cp,              # > clamp handled later
        win    = win_pct(cp),
        cp     = pmax(pmin(cp, clamp), -clamp)
      ),
      played           = m$played,
      played_san       = if (length(played_san)) played_san[1] else NA_character_,
      cp_raw           = cp,
      mate             = ifelse(
        m$score_type == "mate",
        ifelse(m$score > 0, "Forces mate", "Allows mate"),
        NA_character_
      ),
      stringsAsFactors = FALSE
    )
  }))
}

# The fill scale for each `fill` choice. `q` holds the quantile breaks for
# "loss_q".
heatmap_fill_scale <- function(fill, clamp, q = NULL) {
  if (fill == "loss_q") {
    return(ggplot2::scale_fill_gradient(
      low      = "#f7f7f7",
      high     = "#404040",
      limits   = c(0, 1),
      breaks   = q$p,
      labels   = round(q$cp),
      name     = "Centipawns Lost\nvs. Best Move\n(quantile-spaced)",
      na.value = NA,
      guide    = ggplot2::guide_colourbar(reverse = TRUE, order = 2)
    ))
  }
  if (fill == "loss") {
    # 0 to clamp: a gradient from near-white to 60% black; above clamp: a
    # solid 80% black band, joined to the gradient in the same legend bar
    brk <- unique(c(pretty(c(0, clamp), n = 3), clamp))
    brk <- brk[brk <= clamp]
    top <- 1.25 * clamp
    guide <- if (ggplot2_at_least("3.5.0")) {
      ggplot2::guide_colourbar(
        reverse = TRUE,
        order   = 2,
        nbin    = 600,
        theme   = ggplot2::theme(legend.key.height = grid::unit(4.5, "cm"))
      )
    } else {
      ggplot2::guide_colourbar(
        reverse   = TRUE,
        order     = 2,
        nbin      = 600,
        barheight = grid::unit(4.5, "cm")
      )
    }
    return(ggplot2::scale_fill_gradientn(
      colours  = c("#f7f7f7", "#666666", "#333333", "#333333"),
      values   = c(0, clamp, clamp * 1.001, top) / top,
      limits   = c(0, top),
      breaks   = c(brk, 1.125 * clamp),
      labels   = c(format(brk, trim = TRUE), paste0(">", clamp)),
      name     = "Centipawns Lost\nvs. Best Move",
      na.value = NA,
      guide    = guide
    ))
  }
  ggplot2::scale_fill_gradient2(
    low      = "#b2182b",
    mid      = "#f7f7f7",
    high     = "#2166ac",
    midpoint = if (fill == "win") 50 else 0,
    limits   = if (fill == "win") c(0, 100) else c(-clamp, clamp),
    name     = if (fill == "win") "Win %" else "cp",
    na.value = NA,
    guide    = ggplot2::guide_colourbar(order = 2)
  )
}

ggplot2_at_least <- function(v) utils::packageVersion("ggplot2") >= v

`%||%` <- function(a, b) if (is.null(a)) b else a

# ---- Custom geoms --------------------------------------------------------

# The played-move bar and the losing-region outline. ggproto objects can
# only be made with ggplot2 loaded, so they're built on first use and
# cached in the package environment `the`.
heatmap_geoms <- function() {
  if (is.null(the$heatmap_geoms)) {
    the$heatmap_geoms <- list(
      played_bar = ggplot2::ggproto(
        "GeomPlayedBar",
        ggplot2::Geom,
        required_aes = c("xmin", "xmax", "y"),
        default_aes  = ggplot2::aes(fill = "white", colour = "black", alpha = NA, vj = 0.5),
        extra_params = c("na.rm", "height", "border"),
        draw_key     = draw_key_played_bar,
        draw_panel   = function(data, panel_params, coord, height = 3.5, border = 0.6) {
          d <- coord$transform(data, panel_params)
          a <- ifelse(is.na(d$alpha), 1, d$alpha)
          # y is the anchor; vj = 1 hangs the bar below it, 0 stands it on top
          played_bar_grob(
            grid::unit(d$xmin, "native"),
            grid::unit(d$xmax - d$xmin, "native"),
            grid::unit(d$y, "native") + (0.5 - d$vj) * grid::unit(height, "pt"),
            scales::alpha(d$fill, a),
            scales::alpha(d$colour, a),
            height,
            border
          )
        }
      ),
      inset_box = ggplot2::ggproto(
        "GeomInsetBox",
        ggplot2::Geom,
        required_aes = c("xmin", "xmax", "ymin", "ymax"),
        default_aes  = ggplot2::aes(colour = "orchid1", linetype = "solid"),
        extra_params = c("na.rm", "border"),
        draw_key     = draw_key_inset_box,
        draw_panel   = function(data, panel_params, coord, border = 1) {
          d <- coord$transform(data, panel_params)
          inset_box_grob(
            grid::unit(d$xmin, "native"),
            grid::unit(d$xmax - d$xmin, "native"),
            grid::unit(d$ymin, "native"),
            grid::unit(d$ymax - d$ymin, "native"),
            d$colour,
            border
          )
        }
      )
    )
  }
  the$heatmap_geoms
}

# One bar: a frame of four thin rectangles around an inset fill, so the
# border sits inside the bar (flush with xmin/xmax) and nothing overlaps (no
# darker corners under transparency). x0, w and yc are units; height and
# border are in points.
played_bar_grob <- function(x0, w, yc, fill, colour, height, border) {
  hh    <- grid::unit(height, "pt")
  bb    <- grid::unit(border, "pt")
  frame <- grid::gpar(fill = colour, col = NA)
  grid::grobTree(
    grid::rectGrob(
      x0 + bb, yc, w - 2 * bb, hh - 2 * bb,
      just = c("left", "centre"),
      gp   = grid::gpar(fill = fill, col = NA)
    ),
    grid::rectGrob(x0, yc + hh / 2, w, bb, just = c("left", "top"), gp = frame),
    grid::rectGrob(x0, yc - hh / 2, w, bb, just = c("left", "bottom"), gp = frame),
    grid::rectGrob(x0, yc, bb, hh - 2 * bb, just = c("left", "centre"), gp = frame),
    grid::rectGrob(x0 + w, yc, bb, hh - 2 * bb, just = c("right", "centre"), gp = frame)
  )
}

draw_key_played_bar <- function(data, params, size) {
  a <- if (is.na(data$alpha)) 1 else data$alpha
  played_bar_grob(
    grid::unit(0.05, "npc"),
    grid::unit(0.9, "npc"),
    grid::unit(0.5, "npc"),
    scales::alpha(data$fill, a),
    scales::alpha(data$colour, a),
    params$height %||% 3.5,
    params$border %||% 0.6
  )
}

# Outline of a box drawn just inside xmin/xmax/ymin/ymax (four strips, no
# fill), so it never spills past the column edges.
inset_box_grob <- function(x0, w, y0, h, colour, border) {
  bb <- grid::unit(border, "pt")
  gp <- grid::gpar(fill = colour, col = NA)
  grid::grobTree(
    grid::rectGrob(x0, y0 + h, w, bb, just = c("left", "top"), gp = gp),
    grid::rectGrob(x0, y0, w, bb, just = c("left", "bottom"), gp = gp),
    grid::rectGrob(x0, y0 + bb, bb, h - 2 * bb, just = c("left", "bottom"), gp = gp),
    grid::rectGrob(x0 + w, y0 + bb, bb, h - 2 * bb, just = c("right", "bottom"), gp = gp)
  )
}

draw_key_inset_box <- function(data, params, size) {
  inset_box_grob(
    grid::unit(0.15, "npc"),
    grid::unit(0.7, "npc"),
    grid::unit(0.15, "npc"),
    grid::unit(0.7, "npc"),
    params$colour %||% data$colour,
    params$border %||% 1
  )
}

# ---- Title, subtitle, strips, caption ------------------------------------

# One PGN tag from the `headers` attribute; NA when the tag is missing or a
# placeholder ("?", "????.??.??").
pgn_tag <- function(x, k) {
  h <- attr(x, "headers")
  v <- if (!is.null(h) && k %in% names(h)) h[[k]] else NA_character_
  if (is.na(v) || v %in% c("", "?", "-", "????.??.??")) NA_character_ else unname(v)
}

# "Rated correspondence  |  2026-11-01 20:59 EST" (the game id goes in the
# plot tag)
game_title <- function(x, tz = "") {
  ev   <- pgn_tag(x, "Event")
  type <- if (!is.na(ev)) {
    t <- sub("\\s+game$", "", ev, ignore.case = TRUE)   # "rated correspondence game"
    paste0(toupper(substr(t, 1, 1)), substring(t, 2))
  } else {
    NA_character_
  }

  d    <- pgn_tag(x, "UTCDate")
  tm   <- pgn_tag(x, "UTCTime")
  when <- if (!is.na(d) && !is.na(tm)) {
    s <- as.POSIXct(paste(d, tm), format = "%Y.%m.%d %H:%M:%S", tz = "UTC")
    format(s, "%Y-%m-%d %H:%M %Z", tz = tz)
  } else {
    d <- if (is.na(d)) pgn_tag(x, "Date") else d
    if (is.na(d)) NA_character_ else gsub(".", "-", d, fixed = TRUE)
  }

  parts <- c(type, when)
  parts <- parts[!is.na(parts)]
  if (length(parts)) paste(parts, collapse = title_sep) else NULL
}

# The GameId tag, else the last piece of a Site that is a URL (as on
# Lichess, "https://lichess.org/<id>"); NULL when neither. A Site that is a
# place ("Paris FRA") is not an id.
game_id <- function(x) {
  id   <- pgn_tag(x, "GameId")
  site <- pgn_tag(x, "Site")
  if (is.na(id) && !is.na(site) && grepl("^https?://", site)) id <- basename(site)
  if (is.na(id)) NULL else id
}

# The game id goes in the plot tag, styled like the title and pinned to the
# top-right corner, so it sits on the title's line at the opposite end.
# ggplot2 >= 3.5 can place the tag inside the plot area (level with the
# title); older versions only take a position in npc of the whole image, so
# that one is pulled in by roughly the plot margin.
id_tag_theme <- function() {
  style <- ggplot2::element_text(face = "bold", size = ggplot2::rel(1.2), hjust = 1, vjust = 1)
  if (ggplot2_at_least("3.5.0")) {
    ggplot2::theme(
      plot.tag          = style,
      plot.tag.position = "topright",
      plot.tag.location = "plot"
    )
  } else {
    ggplot2::theme(plot.tag = style, plot.tag.position = c(0.994, 0.99))
  }
}

# Divider between parts of the title, subtitle, strips and caption: a
# middle dot with two spaces either side. Written as an escape so it
# survives files read in a non-UTF-8 locale.
title_sep <- "  \u00b7  "

# The subtitle is drawn as markdown when ggtext is installed (coloured
# rating changes, italics for missing fields); otherwise as plain text.
use_markdown <- function() requireNamespace("ggtext", quietly = TRUE)

subtitle_element <- function(...) {
  if (use_markdown()) ggtext::element_markdown(...) else ggplot2::element_text(...)
}

# Backslash-escape markdown punctuation, so names like "_foo_" print as typed
md_escape <- function(s) gsub("([\\\\`*_{}\\[\\]()#+.!<>|\\-])", "\\\\\\1", s, perl = TRUE)

# Colours for rating changes: the same green/red as forced/conceded mates
rating_up_col   <- "#41ab5d"
rating_down_col <- "#d7301f"

# One player's part of the subtitle, e.g. "White: Paul Morphy (2690) +8".
# A field missing for this player but present for the other is shown as
# missing ("unknown", "(?)", in italics); a field missing for both is left
# out.
player_part <- function(x, colour, md = use_markdown()) {
  other <- setdiff(c("White", "Black"), colour)
  get   <- function(col, suffix = "") pgn_tag(x, paste0(col, suffix))
  miss  <- function(txt) if (md) paste0("*", txt, "*") else txt
  esc   <- function(txt) if (md) md_escape(txt) else txt

  nm   <- get(colour)
  nm_o <- get(other)
  if (is.na(nm) && is.na(nm_o)) return(NULL)
  name <- if (is.na(nm)) miss("unknown") else esc(nm)

  elo    <- get(colour, "Elo")
  elo_o  <- get(other, "Elo")
  rating <- if (!is.na(elo)) {
    sprintf(" (%s)", elo)
  } else if (!is.na(elo_o)) {
    paste0(" (", miss("?"), ")")
  } else {
    ""
  }

  d    <- get(colour, "RatingDiff")
  d_o  <- get(other, "RatingDiff")
  diff <- if (!is.na(d)) {
    v   <- suppressWarnings(as.numeric(d))
    col <- if (is.na(v) || v == 0) NA else if (v > 0) rating_up_col else rating_down_col
    if (md && !is.na(col)) {
      sprintf(" <span style='color:%s'>%s</span>", col, esc(d))
    } else {
      paste0(" ", esc(d))
    }
  } else if (!is.na(d_o)) {
    paste0(" ", miss("?"))
  } else {
    ""
  }

  paste0(colour, ": ", name, rating, diff)
}

# Line 1: "White: Paul Morphy  |  Black: Duke Karl / Count Isouard"
# Line 2: "C41  |  Philidor Defense"   (when tagged)
game_subtitle <- function(x) {
  md      <- use_markdown()
  players <- c(player_part(x, "White", md), player_part(x, "Black", md))
  opening <- c(pgn_tag(x, "ECO"), pgn_tag(x, "Opening"))
  opening <- opening[!is.na(opening)]
  if (md) opening <- md_escape(opening)
  # markdown collapses runs of spaces (no-break and em spaces too), so the
  # subtitle pads its divider with an invisible dot on each side instead,
  # which comes out about as wide as the title's two spaces
  pad   <- "<span style='color:#FFFFFF00'>\u00b7</span>"
  sep   <- if (md) paste0(pad, " \u00b7 ", pad) else title_sep
  lines <- c(
    if (length(players)) paste(players, collapse = sep),
    if (length(opening)) paste(opening, collapse = sep)
  )
  if (length(lines)) paste(lines, collapse = if (md) "<br>" else "\n") else NULL
}

# Panel strips: "White to move  |  Paul Morphy" when the name is known
strip_labels <- function(x, names = TRUE) {
  labs <- c("White to move" = "White to move", "Black to move" = "Black to move")
  if (!names) return(labs)
  for (col in c("White", "Black")) {
    nm  <- pgn_tag(x, col)
    key <- paste(col, "to move")
    if (!is.na(nm)) labs[[key]] <- paste0(key, title_sep, nm)
  }
  labs
}

# "Stockfish 17 | Every legal move scored | Evaluation depth = 10 | Median
# 282K nodes per position"
engine_caption <- function(x) {
  eng <- attr(x, "engine") %||% "Stockfish"
  lim <- attr(x, "limits")
  lab <- c(
    depth    = "Evaluation depth = %s",
    nodes    = "Evaluation nodes = %s",
    movetime = "Evaluation time = %s ms",
    mate     = "Mate search = %s"
  )
  lim_txt <- vapply(names(lim), function(k) {
    sprintf(
      if (k %in% names(lab)) lab[[k]] else paste(k, "= %s"),
      format(lim[[k]], big.mark = ",", scientific = FALSE)
    )
  }, "")
  # One `nodes` value per ply (it's the same on every row of a ply)
  nodes <- stats::median(x$nodes[!duplicated(x$ply)])
  fmt   <- function(n) if (n >= 1e6) sprintf("%.1fM", n / 1e6) else sprintf("%.0fK", n / 1e3)
  paste(
    c(eng, "Every legal move scored", lim_txt, sprintf("Median %s nodes per position", fmt(nodes))),
    collapse = title_sep
  )
}
