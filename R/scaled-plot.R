# Adds real ggplot axes to a canonical plot. The floating-axis plot itself
# (curve, highlighted points, floating axes/ticks/labels) is built exactly
# as canonical_plot() builds it, in floating-axis coordinates -- a scaled
# plot only overlays a second, relabeled reading of those same coordinates
# via scale_x_continuous()/scale_y_continuous(). See
# inst/AI-contexts/scaled-plot.md for the spec this implements.

#' Compute pretty ggplot-axis breaks and their floating-axis positions
#'
#' `scales::extended_breaks()` picks "pretty" break values in the
#' *transformed* (ggplot-axis) space; `inverse` then maps each of those
#' break values back into floating-axis coordinates, which is where the
#' plot's own x/y scale actually lives (the floating-axes plot is never
#' re-expressed in transformed coordinates). Passing the resulting
#' `positions`/`labels` pair as `breaks`/`labels` to
#' `scale_x_continuous()`/`scale_y_continuous()` is what displays
#' transformed values at the correct, untransformed locations.
#'
#' @param range Numeric vector of length 2, in floating-axis coordinates
#'   (`input_range` or `output_range`).
#' @param forward The transformation from floating-axis to ggplot-axis
#'   coordinates (`g()` or `f()`).
#' @param inverse The inverse of `forward` (`ginv()` or `finv()`).
#' @return A list with `positions` (floating-axis coordinates, for
#'   `breaks`) and `labels` (ggplot-axis coordinates, for `labels`).
#' @keywords internal
qa_scaled_breaks <- function(range, forward, inverse) {
  labels <- scales::extended_breaks()(forward(range))
  list(positions = inverse(labels), labels = labels)
}

#' Add relabeled ggplot axes to a canonical plot
#'
#' @param p A ggplot object built by `qa_render_canonical()`, still in
#'   floating-axis coordinates.
#' @param input_range,output_range Numeric vectors of length 2.
#' @param a,x0 Slope and center of the input transformation
#'   `g(x) = a * (x - x0)`.
#' @param A,B Slope and intercept of the output transformation
#'   `f(y) = A * y + B`.
#' @param x_label,y_label Axis titles, passed as `name` to
#'   `scale_x_continuous()`/`scale_y_continuous()`. Default
#'   `ggplot2::waiver()`, i.e. left unset.
#' @param style A style list as returned by `qa_load_style()`; its
#'   `scaled_axes` sub-list (`colour`/`size`/`font`) styles the ggplot
#'   axis lines, ticks, tick labels, and axis titles.
#' @return `p` with `scale_x_continuous()`/`scale_y_continuous()` added,
#'   and the axis line/ticks/text/title theme elements that
#'   `qa_build_ggplot()`'s `theme_void()` had removed restored, styled
#'   per `style$scaled_axes`. Ticks extend outward from the panel, and
#'   the y-axis title is rotated to run parallel to the vertical axis.
#' @keywords internal
qa_add_scaled_axes <- function(p, input_range, output_range, a, x0, A, B,
                               x_label, y_label, style) {
  g    <- function(x) a * (x - x0)
  ginv <- function(y) y / a + x0
  f    <- function(y) A * y + B
  finv <- function(x) (x - B) / A

  x_breaks <- qa_scaled_breaks(input_range, g, ginv)
  y_breaks <- qa_scaled_breaks(output_range, f, finv)

  sa <- style$scaled_axes
  text_style <- ggplot2::element_text(colour = sa$color, family = sa$font,
                                       size = sa$size)

  p +
    ggplot2::scale_x_continuous(
      name = x_label, breaks = x_breaks$positions, labels = x_breaks$labels
    ) +
    ggplot2::scale_y_continuous(
      name = y_label, breaks = y_breaks$positions, labels = y_breaks$labels
    ) +
    ggplot2::theme(
      axis.line   = ggplot2::element_line(colour = sa$color),
      axis.ticks  = ggplot2::element_line(colour = sa$color),
      axis.ticks.length = grid::unit(0.15, "cm"),
      axis.text   = text_style,
      axis.title.x = text_style,
      axis.title.y = ggplot2::element_text(
        colour = sa$color, family = sa$font, size = sa$size, angle = 90
      )
    )
}

#' Generate a scaled plot: a canonical plot with real ggplot axes added
#'
#' Builds the same floating-axes plot as `canonical_plot()`, then overlays
#' real ggplot axes via `scale_x_continuous()`/`scale_y_continuous()`. The
#' overlaid axes are a relabeled reading of the same floating-axis
#' coordinates -- the curve, highlighted points, and floating axes
#' themselves are unchanged and unscaled. Tick positions and labels are
#' related by two linear transformations, `g(x) = a * (x - x0)` for the
#' horizontal axis and `f(y) = A * y + B` for the vertical axis; see
#' `inst/AI-contexts/scaled-plot.md`.
#'
#' Axis lines, ticks, tick labels, and axis titles are styled per the
#' `scaled_axes` sub-list of `inst/overall.yml` (colour, font family,
#' text size); the y-axis title is rotated to run parallel to the
#' vertical axis, and ticks extend outward from the panel.
#'
#' @inheritParams canonical_plot
#' @param a,x0 Slope and center of the input transformation
#'   `g(x) = a * (x - x0)`. Defaults `a = 1`, `x0 = 0`.
#' @param A,B Slope and intercept of the output transformation
#'   `f(y) = A * y + B`. Defaults `A = 1`, `B = 0`.
#' @param x_label,y_label Axis titles for the ggplot horizontal/vertical
#'   axes. Default `ggplot2::waiver()`, i.e. no title.
#'
#' @return A ggplot object (output = "ggplot"), or the path to the
#'   rendered file (output = "png" or "svg").
#' @export
#'
#' @examples
#' \dontrun{
#' scaled_plot(dnorm, A = 100, B = 0, y_label = "percent")
#' }
scaled_plot <- function(fun,
                        highlight = data.frame(
                          input = numeric(0), output = numeric(0)
                        ),
                        discontinuities = numeric(0),
                        input_range = c(-3, 3),
                        output_range = c(-3, 3),
                        a = 1, x0 = 0, A = 1, B = 0,
                        x_label = ggplot2::waiver(),
                        y_label = ggplot2::waiver(),
                        output = c("ggplot", "png", "svg", "javascript"),
                        id = "scaled_plot",
                        out_dir = tempdir(),
                        width = 5, height = 5, dpi = 300,
                        ...) {
  output <- match.arg(output)
  if (identical(output, "javascript")) {
    stop(
      "output = \"javascript\" is not implemented yet. Interactive JS ",
      "widgets for QAfigs are planned but not yet built -- see the ",
      "package roadmap."
    )
  }

  style <- qa_load_style(...)
  p <- qa_render_canonical(
    fun, highlight, discontinuities, input_range, output_range, style
  )
  p <- qa_add_scaled_axes(
    p, input_range, output_range, a, x0, A, B, x_label, y_label, style
  )

  switch(output,
    ggplot = p,
    png    = qa_save_plot(p, id, "png", out_dir, width, height, dpi),
    svg    = qa_save_plot(p, id, "svg", out_dir, width, height, dpi)
  )
}
