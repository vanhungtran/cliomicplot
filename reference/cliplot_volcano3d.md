# 3D Cylindrical Volcano Plot (Interactive Plotly or Static Perspective)

Projects three-way polar coordinates \\(x, y)\\ and omnibus significance
\\z = -\log\_{10}(P)\\ into a three-dimensional cylindrical volcano plot
following volcano3D. Supports both interactive plotly HTML widgets
(`interactive = TRUE`) and static 2.5D perspective ggplot2 figures
(`interactive = FALSE`) for manuscripts and Quarto books.

## Usage

``` r
cliplot_volcano3d(
  polar_obj,
  interactive = TRUE,
  point_size = NULL,
  z_cap = 45,
  label_top = 2,
  title = NULL,
  preset = "nature"
)
```

## Arguments

- polar_obj:

  A `"cli_polar"` object from
  [`cli_calc_polar`](https://vanhungtran.github.io/cliomicplot/reference/cli_calc_polar.md).

- interactive:

  Logical; if `TRUE` (default) and plotly is installed, returns an
  interactive 3D `plotly` object. If `FALSE` (or if plotly is
  unavailable), returns a static `ggplot2` 2.5D cylindrical projection.

- point_size:

  Point size (default `3.0` for plotly, `1.8` for static ggplot).

- z_cap:

  Maximum \\-\log\_{10}(P)\\ cap to keep extreme p-values from
  compressing the cylinder height (default `45`).

- label_top:

  Number of top features per active sector to label with vertical drop
  stems in static mode (default `2`).

- title:

  Optional plot title.

- preset:

  Journal theme preset used in static mode (default `"nature"`).

## Value

A `plotly` widget or `ggplot` object.
