#' Load the shared graphics style from inst/overall.yml
#'
#' Reads the `graphics.canonical` block of overall.yml -- the documented
#' source of truth for QAfigs' shared plot styling -- so that editing
#' overall.yml and reinstalling (or reloading) the package is all it
#' takes to change how `canonical_plot()` renders. `system.file()`
#' resolves to `inst/overall.yml` both for an installed package and
#' under `devtools::load_all()`.
#'
#' @return A list with `sampling`, `curve`, `highlight`, `guides`,
#'   `discontinuity_guides`, `floating_axes`, `scaled_axes`, and `panel`
#'   sub-lists.
#' @keywords internal
qa_load_style <- function(...) {
  dots <- list(...)
  yaml_path <- system.file("overall.yml", package = "QAfigs")
  canonical <- yaml::read_yaml(yaml_path)$graphics$canonical
  for (k in seq_along(dots)) {
    topname <- names(dots)[k]
    if (!topname %in% names(canonical)) {
      stop("Invalid name of top-level style component")
    }
    # fill in any mentioned in the ...
    canonical[[topname]][names(dots[[k]])] <- dots[[k]] 
  }
  canonical[c(
    "sampling", "curve", "highlight", "guides", "discontinuity_guides",
    "floating_axes", "scaled_axes", "panel"
  )]
}

#' Generate the canonical plot for a core modeling function
#'
#' Samples `fun` across `input_range`, builds it using the shared
#' graphics.canonical styling loaded from inst/overall.yml (see
#' `qa_load_style()`), and returns it in the requested form.
#' `canonical_plot()` holds essentially all of the
#' graphics code; per-function wrappers such as `canonical_hill()` (see
#' `R/canonical-wrappers.R`) are thin callers that just supply `fun`,
#' `highlight`, and (where relevant) `discontinuities`.
#'
#' @param fun A vectorized function of one numeric argument to plot.
#' @param highlight A data frame with columns `input` and `output` giving
#'   the points to highlight. Defaults to no highlighted points.
#' @param discontinuities Numeric vector of input-axis locations to mark
#'   with a discontinuity guide line (e.g. an asymptote). Defaults to
#'   none.
#' @param input_range,output_range Numeric vectors of length 2 giving the
#'   plotting window on the input (x) and output (y) axes.
#' @param output One of "ggplot" (default), "png", "svg", or
#'   "javascript". "javascript" is reserved for a planned interactive
#'   widget output and currently errors with an explanatory message.
#' @param id Character, used to name the rendered file when output is
#'   "png" or "svg".
#' @param out_dir Directory to write the rendered file to, when output
#'   is "png" or "svg". Defaults to tempdir().
#' @param width,height,dpi Passed to ggplot2::ggsave() for "png"/"svg"
#'   output.
#' @param ... aspects of the default style to override.
#'
#' @return A ggplot object (output = "ggplot"), or the path to the
#'   rendered file (output = "png" or "svg").
#' @export
#'
#' @examples
#' \dontrun{
#' canonical_plot(dnorm, highlight = data.frame(input = 0, output = dnorm(0)), 
#'                panel = c(border = FALSE)) # don't draw the box border
#' }
canonical_plot <- function(fun,
                           highlight = data.frame(
                             input = numeric(0), output = numeric(0)
                           ),
                           discontinuities = numeric(0),
                           input_range = c(-3, 3),
                           output_range = c(-3, 3),
                           output = c("ggplot", "png", "svg", "javascript"),
                           id = "canonical_plot",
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

  switch(output,
    ggplot = p,
    png    = qa_save_plot(p, id, "png", out_dir, width, height, dpi),
    svg    = qa_save_plot(p, id, "svg", out_dir, width, height, dpi)
  )
}

#' Build the canonical ggplot object shared by canonical_plot() and
#' scaled_plot()
#'
#' Factored out of `canonical_plot()` so that `scaled_plot()` (see
#' `R/scaled-plot.R`) can build the same floating-axes plot and then add
#' real ggplot axes on top, without duplicating the sampling/tick-mark
#' setup.
#'
#' @inheritParams canonical_plot
#' @param style A style list as returned by `qa_load_style()`.
#' @return A ggplot object.
#' @keywords internal
qa_render_canonical <- function(fun, highlight, discontinuities,
                                input_range, output_range, style) {
  curve_df <- qa_sample_curve(
    fun, input_range, output_range, style$sampling$num_points
  )
  tick_df <- qa_tick_df(
    input_range, output_range, style$floating_axes$tick_length
  )
  grid_df <- qa_grid_df(
    input_range, output_range
  )

  qa_build_ggplot(
    curve_df, highlight, tick_df, grid_df, discontinuities,
    input_range, output_range, style
  )
}

#' List the core modeling functions bundled with the package
#'
#' @return A character vector of core-function names, each with a thin
#'   `canonical_<name>()` wrapper -- see `R/canonical-wrappers.R`.
#' @export
list_core_functions <- function() {
  c("flat", "same", "osc", "exp2", "log2", "hill", "hillside", "recip")
}

# --- internal helpers -------------------------------------------------

qa_save_plot <- function(p, id, format, out_dir, width, height, dpi) {
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
  file_path <- file.path(out_dir, paste0(id, ".", format))

  device <- if (format == "svg") svglite::svglite else format

  ggplot2::ggsave(
    filename = file_path, plot = p,
    width = width, height = height, dpi = dpi,
    device = device
  )

  file_path
}
