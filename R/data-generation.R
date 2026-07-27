# Turns a plotting function into an (input, output) sample grid for
# canonical_plot(). Sampling density and the plotting window are the only
# knobs here -- everything else (styling) lives in canonical_plot.R.

#' Sample a function across its plotting window
#'
#' Evaluates `fun` at `num_points` regularly spaced locations across
#' `input_range`, then blanks (sets to NA) any output value that is
#' non-finite or falls outside `output_range` -- this is what produces a
#' clean break in the drawn curve at asymptotes/discontinuities (e.g.
#' recip, log2 near x = 0) without needing per-function gap logic. The
#' resulting data frame is canonical_plot()'s `curve_df`.
#'
#' @param fun A vectorized function of one numeric argument.
#' @param input_range,output_range Numeric vectors of length 2.
#' @param num_points Number of sample points across input_range.
#' @return A data.frame with columns `input` and `output`.
#' @keywords internal
qa_sample_curve <- function(fun, input_range, output_range, num_points) {
  input <- seq(input_range[1], input_range[2], length.out = num_points)
  output <- suppressWarnings(fun(input))

  output[!is.finite(output)] <- NA
  output[output < output_range[1] | output > output_range[2]] <- NA

  data.frame(input = input, output = output)
}
