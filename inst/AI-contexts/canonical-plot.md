# Specification for `canonical_plot()`

## Output

- As requested, return a ggplot object or a PNG or SVG file, or an interactive JavaScript widget

## Inputs

- Accept a function object (`fun`) to evaluate.
- Accept a `highlight` data frame with columns:
    - `input`
    - `output`
- Accept `input_range`, defaulting (via the wrapper) to `c(-3, 3)`.
- Accept `output_range`, defaulting (via the wrapper) to `c(-3, 3)`.
- Sample the function on a regular grid per the sampling: num_points parameter in overall.yml.
- Configurable graphics parameters (colors, line widths, etc.) are read from inst/overall.yml at load time (via `qa_load_style()`), not hard-coded into canonical_plot() -- editing overall.yml and reinstalling/reloading the package is enough to change the styling.
- Accept `output`, defaulting to "ggplot" but accepting "png", "svg", "javascript", and (maybe later) others.

## Function curve

- Plot the function as a **dark blue** line.
- Use a configurable line width.
- Clip naturally to the plotting window.

## Highlight points

- Plot **only** the points supplied in the `highlight` data frame.
- Draw them as translucent black points.
- Use the configured point size.
- Draw the function curve underneath the points.

## Guide lines

For every highlighted point:
  
    - Draw one vertical guide line spanning the entire plotting region.
    - Draw one horizontal guide line spanning the entire plotting region.
    - Use a light gray color.
    - Use a thin line width.
    
For every discontinuity:
    - Draw one vertical guide line spanning the entire plotting region.
    - Use a light red, thin dashed line

## Floating mathematical axes

- Do **not** use the ggplot axes as the visible axes.
- Draw floating axes that intersect at the origin.
- Draw the horizontal floating axis only if `0` lies within the output range.
- Draw the vertical floating axis only if `0` lies within the input range.
- Draw the floating axes in black.
- Each axis should have arrowheads at each end as described in inst/overall.yml

## Tick marks

- Do not use ggplot tick marks for the floating axes.
- Draw tick marks on the floating axes.
- Place ticks at every integer coordinate within the plotting window, excluding zero.
- Do not label the tick marks.
- Tick length is proportional to the overall frame width as specified in inst/overall.yml/floating_axes/tick_length
- Tick marks should go from the axis itself either upward (for the input axis) or rightward (for the output axis)

## Floating axis labels

- Label the horizontal floating axis **"input"**.
- Label the vertical floating axis **"output"**.
- Do not use ggplot axis titles.
- Use the configured font size.
- Align the label with the direction of the axis, e.g. sideways for "output"
- The end of the axis labels should align with the floating axis arrowhead, so that the whole label is inside the plot bounds.

## ggplot frame

- Suppress the normal ggplot axes (for now).
- Suppress ggplot tick marks.
- Suppress ggplot tick labels.
- Do not display a background grid.
- Retain a rectangular panel border (for now).
- Use a white panel background.
- Do not display a plot title.

## Layer order

1. Guide lines for highlighted points
2. Function curve
3. Highlight points
4. Floating axes
5. Tick marks
6. Axis labels
7. Guide lines for discontinuities

## Architecture

- `canonical_plot()` contains essentially all of the graphics code.
- `canonical_flat()`, `canonical_same()`, `canonical_osc()`, etc. are thin wrappers.
- Each wrapper differs only in:
    - the function being plotted,
    - the highlight data,
    - and (possibly later) model-specific default plotting ranges.
- All wrappers use `@inheritParams canonical_plot` so that the documentation lives in one place.
- Support for javascript output ships later. Use a stub for now.
- 
## Internal implementation

Before constructing the ggplot object, `canonical_plot()` should build three data frames:
  
1. **`curve_df`**
    - The sampled function values.
    - Columns:
        - `input`
        - `output`

2. **`highlight_df`**
    - The highlighted points supplied by the wrapper.
    - Columns:
      - `input`
      - `output`

3. **`tick_df`**
    - The integer tick locations used to draw the floating axes.
    - Columns:
        - `direction` (vertical or horizontal)
        - `start_position`
        - `end_position`
