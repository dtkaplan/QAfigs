# Specification for scaled_plot

## Basic properties

- A scaled plot is based on a canonical plot.
- But, whereas a canonical plot has floating axes and no explicit ggplot axes, a scaled plot has
ggplot axes added outside of the canonical plot.
- The relationship between the floating axes and the ggplot axes is based on two linear transformations:
    1. A linear output transformation from the vertical floating axis coordinates to ggplot axes: $f(y) \equiv A y + B$
    2. A linear input transformation from from the horizontal floating axis to ggplot axis: $g(x) \equiv a (x - x_0)$
- The parameters of the transformations, a, x0, A, and B will be accepted as arguments to the scaled plot drawing functions. Default values are:
    - a = 1
    - A = 1
    - x0 = 0
    - B = 0
- The scaled plot should retain all the graphical elements in the canonical plot. The scaled 
plot merely adds ggplot2 axes to the canonical plot. 
- The ggplot y-axis name should be rotated to align with vertical axis.
- The ggplot axis names and tick labels should be in a serif font.
- The ggplot axis tick marks should extend **outside** the graphics frame.

## Function name and signature

- Call the function scaled_plot(). This should mirror canonical_plot() arguments, but adds in a, x0, A and B. In other words
scaled_plot() should call the same helpers as canonical_plot(), but also add in ggplot axes labeled
per the transformation parameters.
- Arguments for the y-axis label and the x-axis label.

## Creating the ggplot axes for a scaled plot

- First, build the canonical plot in the standard way, using the given `input_range` and `output_range`
- Second, calculate pretty axis tick labels for the ggplot horizontal axis using the $g(x)$ transformation applied to the input_range.
- Similarly, calculate pretty axis tick labels for the ggplot vertical axis using the $f(y)$ transformation applied to the output_range.
- Find the appropriate locations for those tick labels in the canonical floating axis coordinate space by applying the inverse transformations to f(y) and g(x):
    - ginv(y) = y / a + x0
    - finv(x) = (x - B)/A
- The asymmetric parameterization of the horizontal and vertical transformations is intentional.
- "Pretty" tick values are computed with `scales::extended_breaks()` (QAfigs depends on {scales} for
this), applied to the transformed range, not base R's `pretty()`.
- Add the ggplot axes to the graphics frame using `scale_y_continuous()` and `scale_x_continuous()`
- theme_void() is **not** appropriate for scaled_plot(). Use a theme that allows ggplot axes along with axis tick marks and labels and an axis label.
- The ggplot axes are merely relabeled versions of what would otherwise be the default ggplot axes.

