# Plot basis functions

Plots basis functions using ggplot2

## Usage

``` r
# S3 method for class 'basis'
draw(
  object,
  legend = FALSE,
  labeller = NULL,
  ylab = NULL,
  title = NULL,
  subtitle = NULL,
  caption = NULL,
  ncol = NULL,
  nrow = NULL,
  angle = NULL,
  guides = "keep",
  contour = TRUE,
  n_contour = 10,
  contour_col = "black",
  ...,
  variables = NULL,
  contour_labels = FALSE,
  surface = c("raster", "tile", "3d"),
  surface_3d = list()
)
```

## Arguments

- object:

  an object, the result of a call to
  [`basis()`](https://gavinsimpson.github.io/gratia/reference/basis.md).

- legend:

  Logical. Show the legend for basis functions or surface values?

- labeller:

  a labeller function with which to label facets. The default is to use
  [`ggplot2::label_both()`](https://ggplot2.tidyverse.org/reference/labellers.html).

- ylab:

  character or expression; the label for the y axis. If not supplied, a
  suitable label will be generated from `object`.

- title:

  character or expression; the title for the plot. See
  [`ggplot2::labs()`](https://ggplot2.tidyverse.org/reference/labs.html).

- subtitle:

  character or expression; the subtitle for the plot. See
  [`ggplot2::labs()`](https://ggplot2.tidyverse.org/reference/labs.html).

- caption:

  character or expression; the plot caption. See
  [`ggplot2::labs()`](https://ggplot2.tidyverse.org/reference/labs.html).

- ncol, nrow:

  numeric; the numbers of rows and columns over which to spread the
  plots

- angle:

  numeric; the angle at which the x axis tick labels are to be drawn
  passed to the `angle` argument of
  [`ggplot2::guide_axis()`](https://ggplot2.tidyverse.org/reference/guide_axis.html).

- guides:

  character; one of `"keep"` (the default), `"collect"`, or `"auto"`.
  Passed to
  [`patchwork::plot_layout()`](https://patchwork.data-imaginist.com/reference/plot_layout.html)

- contour:

  Logical. Draw contour lines on surfaces?

- n_contour:

  numeric; the number of contour bins. Will result in `n_contour - 1`
  contour lines being drawn. See
  [`ggplot2::geom_contour()`](https://ggplot2.tidyverse.org/reference/geom_contour.html).

- contour_col:

  Deprecated; use
  [`gratia_theme_get()`](https://gavinsimpson.github.io/gratia/reference/gratia_theme_get.md)
  theme settings instead. Colour specification for contour lines.

- ...:

  Additional arguments passed to
  [`patchwork::wrap_plots()`](https://patchwork.data-imaginist.com/reference/wrap_plots.html).

- variables:

  Character vector giving every covariate of the selected smooths
  exactly once, in plotting order: x, y, then the conditioning covariate
  for 3D smooths, or facet rows and columns for 4D smooths. When
  supplied, selected smooths must use the same covariates. Use fitted
  coordinate names, such as `"log(x)"` for a transformed covariate. The
  default, `NULL`, favours a two-variable tensor margin for x and y,
  otherwise retaining fitted order. Grid resolution follows this order.
  Supplied `data` are evaluated unchanged. Drawing saved estimates can
  change the order but uses only points already evaluated; evaluate
  again to change grid resolution or conditioning values. Continuous
  covariates must precede factors. Spherical smooths retain their
  latitude/longitude convention and do not support reordering.

- contour_labels:

  Logical. Label contour lines on two-dimensional surfaces with their
  values? Defaults to `FALSE`. Labels require the geomtextpath package
  and are drawn only where contours are enabled. If geomtextpath is
  unavailable, the contour lines are drawn without labels.

- surface:

  How to draw surfaces over two numeric axes. Choose `"raster"` (the
  default), `"tile"`, or `"3d"`. The last option uses the optional
  ggcube package and maps the basis value to both height and colour.
  One-dimensional basis functions remain curves.

- surface_3d:

  A named list of view options passed to
  [`ggcube::coord_3d()`](https://matthewkling.github.io/ggcube/reference/coord_3d.html)
  for all 3D surfaces, for example `list(yaw = 45, persp = FALSE)`.

## Value

A `patchwork` object.

## Details

For smooths of three or four covariates, each basis function has its own
plot. The first two covariates define the surface axes. Three-covariate
smooths have wrapped facets for the third covariate; four-covariate
smooths have the third covariate in rows and the fourth in columns.
`ncol` and `nrow` control the outer arrangement of plots. Within each
smooth, all panels share the same colour scale and, for 3D surfaces, the
same height scale. Use `variables` in
[`basis()`](https://gavinsimpson.github.io/gratia/reference/basis.md) to
choose the axes before grid generation, or here to rearrange existing
evaluations without resampling. Surface plots include contour lines by
default, matching
[`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md).
Use `contour = FALSE` to draw surfaces without contour lines.

Factor-by bases from smooth specifications are drawn once for the whole
factor-by set, using evaluations from all available levels. For fitted
models, `basis(model)` returns coefficient-weighted contributions, which
remain separate for each level. Use `basis(model, unweighted = TRUE)` to
draw the shared basis once. Subsetting the basis before drawing
restricts the plot to the retained evaluations and basis functions.

## Label layout

Pass `label_control = draw_label_control(...)` to
[`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md) to
wrap discrete axis labels and legend text, stagger discrete tick labels,
or adjust legend and colour-bar layout. Settings apply to each panel,
including unwrapped plot lists. See
[`draw_label_control()`](https://gavinsimpson.github.io/gratia/reference/draw_label_control.md)
for the available settings.

## Author

Gavin L. Simpson

## Examples

``` r
load_mgcv()
# Simulate an additive Gaussian response and fit a GAM
df <- data_sim("eg1", n = 200, seed = 42)
m <- gam(y ~ s(x0) + s(x1) + s(x2) + s(x3), data = df, method = "REML")

# Plot the coefficient-weighted basis functions for one smooth
bf <- basis(m, select = "s(x2)")
draw(bf)


# \donttest{
# Compare the first basis function over x0 and x1 at three values of x2
if (requireNamespace("ggcube", quietly = TRUE)) {
  grid <- expand.grid(x0 = seq(0, 1, length.out = 9),
    x1 = seq(0, 1, length.out = 9), x2 = c(0, 0.5, 1))
  b <- basis(s(x0, x1, x2, k = 12), data = df, at = grid)
  draw(b[b$.bf == "1", ], surface = "3d")
}

# }
```
