# Builds the canonical ggplot for a core function: a coordinate-cross
# ("floating axes") style plot through the origin, no default panel
# grid/ticks, optional highlighted points with guide lines, and optional
# discontinuity guide lines. All visual parameters are passed in via
# `style` (loaded from inst/overall.yml by qa_load_style() in
# canonical_plot.R) -- this file should not need per-function styling
# logic, only per-function *data*.

utils::globalVariables(c("input", "output"))

#' Build the tick-mark segments for the floating axes
#'
#' Each row is one tick mark, expressed as a line segment (`start_position`
#' to `end_position`, each an (x, y) pair) rather than a bare coordinate.
#' Tick length is proportional to the span of the axis a tick mark
#' crosses: a tick on the horizontal (input) axis is a short vertical
#' stroke, so its length scales with `output_range`; a tick on the
#' vertical (output) axis is a short horizontal stroke, so its length
#' scales with `input_range`. Per the spec, each tick runs from the axis
#' itself outward in a single direction -- upward for the input axis,
#' rightward for the output axis -- rather than straddling the axis.
#'
#' @param input_range,output_range Numeric vectors of length 2.
#' @param tick_length Tick length as a fraction of the axis span it
#'   crosses.
#' @return A data.frame with columns `direction` ("vertical" or
#'   "horizontal"), `start_position`, and `end_position` (list-columns of
#'   (x, y) pairs).
#' @keywords internal
qa_tick_df <- function(input_range, output_range, tick_length) {
  x_ticks <- setdiff(seq(ceiling(input_range[1]), floor(input_range[2])), 0)
  y_ticks <- setdiff(seq(ceiling(output_range[1]), floor(output_range[2])), 0)

  len_on_horizontal_axis <- tick_length * diff(output_range)
  len_on_vertical_axis   <- tick_length * diff(input_range)

  vertical <- lapply(x_ticks, function(v) {
    list(
      direction = "vertical",
      start_position = c(v, 0),
      end_position   = c(v, len_on_horizontal_axis)
    )
  })
  horizontal <- lapply(y_ticks, function(v) {
    list(
      direction = "horizontal",
      start_position = c(0, v),
      end_position   = c(len_on_vertical_axis, v)
    )
  })

  rows <- c(vertical, horizontal)
  data.frame(
    direction = vapply(rows, `[[`, character(1), "direction"),
    start_position = I(lapply(rows, `[[`, "start_position")),
    end_position   = I(lapply(rows, `[[`, "end_position"))
  )
}

#' @keywords internal
qa_grid_df <- function(input_range, output_range) {
  # same as for tick-marks
  x_ticks <- setdiff(seq(ceiling(input_range[1]), floor(input_range[2])), 0)
  y_ticks <- setdiff(seq(ceiling(output_range[1]), floor(output_range[2])), 0)
  
  grid <- rbind(
    data.frame(
      xstart = x_ticks,
      xend = x_ticks,
      ystart = output_range[1],
      yend = output_range[2]
    ),
    data.frame(
      ystart = y_ticks,
      yend = y_ticks,
      xstart = input_range[1],
      xend = input_range[2]
    )
  )
}

#' Locate where each drawn curve segment exits the plotting frame
#'
#' `qa_sample_curve()` blanks (sets to NA) any point outside the
#' plotting window, so `geom_line()` already breaks the curve into
#' separate visual segments at those points. Every endpoint of every
#' such segment therefore sits at a frame boundary -- either the
#' left/right edge of `input_range`, or wherever the curve was blanked
#' because it crossed the top/bottom edge of `output_range` -- which is
#' exactly where an exit arrowhead belongs.
#'
#' @param curve_df Sampled curve from qa_sample_curve(), columns `input`
#'   and `output`, with out-of-window points already set to NA.
#' @return A data.frame with columns `x`, `y`, `xend`, `yend`: two rows
#'   per segment (one per end), each the last two samples of that end of
#'   the segment, in order from interior to boundary -- so `geom_segment()`
#'   with `arrow` places the arrowhead at (`xend`, `yend`), pointing in
#'   the curve's direction of travel at that exit point.
#' @keywords internal
qa_curve_exit_segments <- function(curve_df) {
  runs <- rle(!is.na(curve_df$output))
  run_ends <- cumsum(runs$lengths)
  run_starts <- run_ends - runs$lengths + 1

  segments <- Map(
    function(s, e) s:e, run_starts[runs$values], run_ends[runs$values]
  )
  segments <- Filter(function(idx) length(idx) >= 2, segments)

  rows <- lapply(segments, function(idx) {
    head_idx <- idx[2:1]
    tail_idx <- utils::tail(idx, 2)
    data.frame(
      x    = curve_df$input[c(head_idx[1], tail_idx[1])],
      y    = curve_df$output[c(head_idx[1], tail_idx[1])],
      xend = curve_df$input[c(head_idx[2], tail_idx[2])],
      yend = curve_df$output[c(head_idx[2], tail_idx[2])]
    )
  })

  if (length(rows) == 0) {
    return(data.frame(
      x = numeric(0), y = numeric(0), xend = numeric(0), yend = numeric(0)
    ))
  }
  do.call(rbind, rows)
}

#' Build the canonical ggplot for a core function
#'
#' @param curve_df Sampled curve from qa_sample_curve(), columns `input`
#'   and `output`.
#' @param highlight_df Highlighted points, columns `input` and `output`.
#' @param tick_df Tick-mark segments from qa_tick_df().
#' @param discontinuities Numeric vector of input-axis locations to mark
#'   with a discontinuity guide line.
#' @param input_range,output_range Numeric vectors of length 2.
#' @param style A style list as returned by `qa_load_style()`
#'   (curve/highlight/guides/discontinuity_guides/floating_axes/panel
#'   sub-lists).
#' @return A ggplot object.
#' @keywords internal
qa_build_ggplot <- function(curve_df, highlight_df, tick_df, grid_df, discontinuities,
                            input_range, output_range, style) {
  curve <- style$curve
  hl    <- style$highlight
  gd    <- style$guides
  dgd   <- style$discontinuity_guides
  fa    <- style$floating_axes
  panel <- style$panel

  show_horizontal_axis <- output_range[1] <= 0 && output_range[2] >= 0
  show_vertical_axis   <- input_range[1] <= 0 && input_range[2] >= 0

  p <- ggplot2::ggplot()

  # --- 1. guide lines for highlighted points ---
  if (nrow(highlight_df) > 0) {
    p <- p +
      ggplot2::annotate(
        "segment",
        x = highlight_df$input, xend = highlight_df$input,
        y = output_range[1], yend = output_range[2],
        colour = gd$colour, linewidth = gd$linewidth, linetype = gd$linetype
      ) +
      ggplot2::annotate(
        "segment",
        x = input_range[1], xend = input_range[2],
        y = highlight_df$output, yend = highlight_df$output,
        colour = gd$colour, linewidth = gd$linewidth, linetype = gd$linetype
      )
  }

  # --- 2. the function curve ---
  p <- p + ggplot2::geom_line(
    data = curve_df, ggplot2::aes(x = input, y = output), # nolint
    colour = curve$colour, linewidth = curve$linewidth,
    lineend = curve$lineend, na.rm = TRUE
  )

  # --- 2b. arrowheads where each curve segment exits the plotting frame ---
  exit_df <- qa_curve_exit_segments(curve_df)
  if (nrow(exit_df) > 0) {
    curve_arrow <- grid::arrow(
      length = grid::unit(curve$arrow$length_cm, "cm"),
      angle = curve$arrow$angle, type = curve$arrow$type, ends = "last"
    )
    p <- p + ggplot2::annotate(
      "segment",
      x = exit_df$x, y = exit_df$y, xend = exit_df$xend, yend = exit_df$yend,
      colour = curve$colour, linewidth = curve$linewidth,
      lineend = curve$lineend, arrow = curve_arrow
    )
  }

  # The grid, if any
  if (style$floating_axes$grid) {
    p <- p + ggplot2::annotate(
      "segment",
      x = grid_df$xstart,
      xend = grid_df$xend,
      y = grid_df$ystart,
      yend = grid_df$yend,
      colour = fa$colour, linewidth = fa$linewidth,
      alpha = 0.3
    )
  }
  
  # --- 3. highlighted points, on top of the curve ---
  if (nrow(highlight_df) > 0) {
    p <- p + ggplot2::geom_point(
      data = highlight_df, ggplot2::aes(x = input, y = output), # nolint
      colour = hl$colour, alpha = hl$alpha, size = hl$size
    )
  }

  # --- 4. floating axes through the origin, arrowheads at each end ---
  axis_arrow <- grid::arrow(
    length = grid::unit(fa$arrow$length_cm, "cm"),
    angle = fa$arrow$angle, type = fa$arrow$type, ends = "both"
  )
  if (show_horizontal_axis) {
    p <- p + ggplot2::annotate(
      "segment", x = input_range[1], xend = input_range[2], y = 0, yend = 0,
      colour = fa$colour, linewidth = fa$linewidth, arrow = axis_arrow
    )
  }
  if (show_vertical_axis) {
    p <- p + ggplot2::annotate(
      "segment", x = 0, xend = 0, y = output_range[1], yend = output_range[2],
      colour = fa$colour, linewidth = fa$linewidth, arrow = axis_arrow
    )
  }

  # --- 5. tick marks, only on axes that are actually drawn ---
  ticks <- tick_df[
    (tick_df$direction == "vertical" & show_horizontal_axis) |
      (tick_df$direction == "horizontal" & show_vertical_axis),
  ]
  if (nrow(ticks) > 0) {
    starts <- do.call(rbind, ticks$start_position)
    ends   <- do.call(rbind, ticks$end_position)
    p <- p + ggplot2::annotate(
      "segment",
      x = starts[, 1], xend = ends[, 1], y = starts[, 2], yend = ends[, 2],
      colour = fa$colour, linewidth = fa$linewidth
    )
  }

  # --- 6. axis end labels, aligned with the direction of their axis ---
  # Inset from the arrow tip (rather than anchored flush on it) so the
  # label sits fully inside the panel with visible clearance from the
  # border, instead of touching it edge-to-edge.
  len_on_horizontal_axis <- fa$tick_length * diff(output_range)
  len_on_vertical_axis   <- fa$tick_length * diff(input_range)
  label_inset_x <- fa$tick_length * diff(input_range)
  label_inset_y <- fa$tick_length * diff(output_range)
  if (show_horizontal_axis) {
    p <- p + ggplot2::annotate(
      "text", x = input_range[2] - label_inset_x, y = -len_on_horizontal_axis,
      label = fa$labels$input, hjust = 1, vjust = 1, angle = 0,
      size = fa$labels$size, colour = fa$colour
    )
  }
  if (show_vertical_axis) {
    p <- p + ggplot2::annotate(
      "text", x = -len_on_vertical_axis, y = output_range[2] - label_inset_y,
      label = fa$labels$output, hjust = 1, vjust = 0, angle = 90,
      size = fa$labels$size, colour = fa$colour
    )
  }

  # --- 7. guide lines for discontinuities, drawn last so they sit on top ---
  if (length(discontinuities) > 0) {
    p <- p + ggplot2::annotate(
      "segment",
      x = discontinuities, xend = discontinuities,
      y = output_range[1], yend = output_range[2],
      colour = dgd$colour, linewidth = dgd$linewidth, linetype = dgd$linetype
    )
  }

  # --- coordinate system + panel styling ---
  p <- p + ggplot2::coord_cartesian(
    xlim = input_range, ylim = output_range, expand = FALSE
  )
  p <- p + ggplot2::theme_void(base_size = 13)

  p <- p + ggplot2::theme(
    panel.background = ggplot2::element_rect(
      fill = panel$background, colour = NA
    ),
    plot.background = ggplot2::element_rect(
      fill = panel$background, colour = NA
    )
  )
  if (isTRUE(panel$border)) {
    p <- p + ggplot2::theme(
      panel.border = ggplot2::element_rect(
        colour = "black", fill = NA, linewidth = 0.5
      )
    )
  }

  p
}
