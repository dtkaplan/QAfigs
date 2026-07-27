# Thin per-function wrappers around canonical_plot(). Each supplies only
# the function to plot, its highlighted points, and (where relevant) its
# discontinuities -- nothing else differs between them. Mirrors the
# core-functions catalog in inst/overall.yml.

#' Canonical plot of flat(x) = 1
#'
#' @inheritParams canonical_plot
#' @export
canonical_flat <- function(input_range = c(-3, 3), output_range = c(-3, 3),
                           output = "ggplot", ...) {
  canonical_plot(
    fun = function(x) rep(1, length(x)),
    highlight = data.frame(input = numeric(0), output = numeric(0)),
    input_range = input_range, output_range = output_range,
    output = output, id = "FLAT", ...
  )
}

#' Canonical plot of same(x) = x
#'
#' @inheritParams canonical_plot
#' @export
canonical_same <- function(input_range = c(-3, 3), output_range = c(-3, 3),
                           output = "ggplot", ...) {
  inputs <- c(0, 1)
  canonical_plot(
    fun = function(x) x,
    highlight = data.frame(input = inputs, output = inputs),
    input_range = input_range, output_range = output_range,
    output = output, id = "SAME", ...
  )
}

#' Canonical plot of osc(x) = sin(2 * pi * x)
#'
#' @inheritParams canonical_plot
#' @export
canonical_osc <- function(input_range = c(-3, 3), output_range = c(-3, 3),
                          output = "ggplot", ...) {
  fun <- function(x) sin(2 * pi * x)
  inputs <- c(0, 0.5, 1)
  canonical_plot(
    fun = fun,
    highlight = data.frame(input = inputs, output = fun(inputs)),
    input_range = input_range, output_range = output_range,
    output = output, id = "OSC", ...
  )
}

#' Canonical plot of exp2(x) = 2^x
#'
#' @inheritParams canonical_plot
#' @export
canonical_exp2 <- function(input_range = c(-3, 3), output_range = c(-3, 3),
                           output = "ggplot", ...) {
  fun <- function(x) 2^x
  inputs <- c(0, 1)
  canonical_plot(
    fun = fun,
    highlight = data.frame(input = inputs, output = fun(inputs)),
    input_range = input_range, output_range = output_range,
    output = output, id = "EXP2", ...
  )
}

#' Canonical plot of log2(x)
#'
#' @inheritParams canonical_plot
#' @export
canonical_log2 <- function(input_range = c(-3, 3), output_range = c(-3, 3),
                           output = "ggplot", ...) {
  inputs <- c(1, 2)
  canonical_plot(
    fun = log2,
    highlight = data.frame(input = inputs, output = log2(inputs)),
    discontinuities = 0,
    input_range = input_range, output_range = output_range,
    output = output, id = "LOG2", ...
  )
}

#' Canonical plot of hill(x), the standard normal density
#'
#' @inheritParams canonical_plot
#' @export
canonical_hill <- function(input_range = c(-3, 3), output_range = c(-3, 3),
                           output = "ggplot", ...) {
  inputs <- c(0, 2, -2)
  canonical_plot(
    fun = stats::dnorm,
    highlight = data.frame(input = inputs, output = stats::dnorm(inputs)),
    input_range = input_range, output_range = output_range,
    output = output, id = "HILL", ...
  )
}

#' Canonical plot of hillside(x), the standard normal CDF
#'
#' @inheritParams canonical_plot
#' @export
canonical_hillside <- function(input_range = c(-3, 3),
                               output_range = c(-3, 3),
                               output = "ggplot", ...) {
  inputs <- 1
  canonical_plot(
    fun = stats::pnorm,
    highlight = data.frame(input = inputs, output = stats::pnorm(inputs)),
    input_range = input_range, output_range = output_range,
    output = output, id = "HILLSIDE", ...
  )
}

#' Canonical plot of recip(x) = 1/x
#'
#' @inheritParams canonical_plot
#' @export
canonical_recip <- function(input_range = c(-3, 3), output_range = c(-3, 3),
                            output = "ggplot", ...) {
  inputs <- c(-1, 1)
  canonical_plot(
    fun = function(x) 1 / x,
    highlight = data.frame(input = inputs, output = 1 / inputs),
    discontinuities = 0,
    input_range = input_range, output_range = output_range,
    output = output, id = "RECIP", ...
  )
}
