# QAfigs

[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](LICENSE.md)

Canonical figures for a quantitative argument textbook.

## How it fits together

```
fun/highlight/discontinuities  →  qa_sample_curve() + qa_tick_df()  →  qa_build_ggplot()  →  canonical_plot()
(supplied by a thin wrapper)      (sample the curve, place ticks)     (floating-axes plot)   (dispatch to output)
```

`canonical_plot()` takes a plain R function to plot (`fun`), a data frame
of points to highlight, and (optionally) a vector of input-axis
discontinuities -- it holds essentially all of the graphics code. Shared
graphics styling (curve colour, guide-line style, tick length, arrowhead
size, panel appearance, ...) is documented in `inst/overall.yml`'s
`graphics.canonical` block, and is loaded from there at run time by
`qa_load_style()` in `R/canonical_plot.R` -- editing `overall.yml` and
reinstalling (or reloading) the package is all it takes to change the
styling. `inst/overall.yml`'s `core-functions` section still doubles as
the reference definitions for the eight wrapper functions below.

The full behavioural spec lives in `inst/AI-contexts/canonical-plot.md`.

## The pieces

- **`R/data-generation.R`** -- `qa_sample_curve()` samples `fun` across
  `input_range` at `sampling.num_points` resolution (from `overall.yml`),
  then sets
  any non-finite or out-of-`output_range` value to `NA`. That's what
  produces the clean break in the curve at an asymptote (e.g. `recip`,
  `log2` near x = 0) -- no separate gap logic needed.
- **`R/plot-builders.R`**
  - `qa_tick_df()` builds one row per integer tick mark (excluding zero)
    on each floating axis, as a line-segment `start_position`/
    `end_position` pair. Tick length is proportional to the span of the
    axis a tick crosses.
  - `qa_build_ggplot()` draws, in order: guide lines (one vertical +
    horizontal pair per highlighted point, plus one dashed line per
    discontinuity), the curve, the highlighted points, the floating
    input/output axes (drawn only if 0 falls inside the corresponding
    range, with arrowheads at both ends), tick marks, and axis end
    labels. Panel/grid/tick-label suppression comes from
    `ggplot2::theme_void()`, with a border/background added back on top.
- **`R/canonical_plot.R`** -- the public entry point and `qa_load_style()`,
  which reads the shared styling from `inst/overall.yml`:
  - `canonical_plot(fun, output = "ggplot")` -- returns the ggplot object.
  - `canonical_plot(fun, output = "png"/"svg", out_dir = ...)` -- renders
    via `ggplot2::ggsave()`; `width`/`height`/`dpi` default to a square
    5in canvas.
  - `canonical_plot(fun, output = "javascript")` -- currently errors with
    an explanatory message; the dispatch point already exists so adding
    the interactive version later won't require reshaping the interface.
  - `list_core_functions()` -- lists the eight core-function names.
- **`R/canonical-wrappers.R`** -- one thin wrapper per core function
  (`canonical_flat()`, `canonical_same()`, ..., `canonical_recip()`).
  Each supplies only `fun`, `highlight`, and (where relevant)
  `discontinuities`, and forwards everything else to `canonical_plot()`.

## Example usage

```r
library(QAfigs)

list_core_functions()
#> [1] "flat" "same" "osc" "exp2" "log2" "hill" "hillside" "recip"

p <- canonical_hill()                          # ggplot object
canonical_recip(output = "svg", out_dir = "figures/")

# canonical_plot() directly, for a function outside the core catalog:
canonical_plot(dnorm, highlight = data.frame(input = 0, output = dnorm(0)))
```

## Extending it

1. **New core modeling function**: add a `canonical_<name>()` wrapper to
   `R/canonical-wrappers.R` following the existing pattern, and add a
   matching entry to `inst/overall.yml`'s `core-functions` section for
   documentation purposes. Add its name to `list_core_functions()`.
2. **New output format**: add a case to the `switch()` in
   `canonical_plot()`.
3. **Changed shared styling**: edit `inst/overall.yml`'s
   `graphics.canonical` block and reinstall (or reload) the package --
   `qa_load_style()` picks it up automatically, no code changes needed.

## Not yet built

- Interactive JS widget output (`output = "javascript"`).
- Rendering `definition.algebraic` (the LaTeX) anywhere.
