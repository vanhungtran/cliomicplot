# Three-Way Polar Volcano Plot Type

Renders a 2D three-way radial polar volcano plot following the volcano3D
methodology (Goldmann & Lewis, *Cell Reports* 2019). Features are
positioned in polar coordinates according to their relative enrichment
across three biological classes and colored using the 7-sector RGB-CMY +
`grey60` scheme.

## Usage

``` r
type_volcano_polar(
  point_size = 2,
  point_alpha = 0.82,
  size_by_sig = TRUE,
  scheme = NULL,
  label_genes = NULL,
  label_top = 2,
  max_overlaps = 25,
  show_axis_labels = TRUE,
  axis_color = "#6B7280",
  force = 2.5,
  seed = 42
)
```

## Arguments

- point_size:

  Base point size (default `2.0`).

- point_alpha:

  Point transparency for significant features (default `0.82`).

- size_by_sig:

  Logical; scale significant point sizes by \\-\log\_{10}(P)\\ (default
  `TRUE`).

- scheme:

  Optional named or length-7 color vector overriding the volcano3D
  palette.

- label_genes:

  Optional character vector of specific gene names to label.

- label_top:

  Integer; automatically label the top `label_top` features per active
  sector ranked by `r * negLogP` (default `2`). Set to `0` or `NULL` to
  suppress automatic labels.

- max_overlaps:

  Maximum label overlaps in `ggrepel` (default `25`).

- show_axis_labels:

  Logical; draw the three group axis titles at the tips of the radial
  spokes (default `TRUE`).

- axis_color:

  Color of radial spokes and concentric grid rings (default
  `"#6B7280"`).

- force:

  Repulsion force in `ggrepel` (default `2.5`).

- seed:

  Random seed for `ggrepel` (default `42`).

## Value

A `cliplot_type` object for use with
[`cliplot`](https://vanhungtran.github.io/cliomicplot/reference/cliplot.md).
