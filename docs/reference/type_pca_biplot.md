# PCA Loading Biplot Plot Type

Creates a publication-ready PCA loading biplot showing variable vectors
radiating from the origin `(0, 0)` in principal component space.
Designed to reveal feature redundancy and dimensional collapse across
multi-metric omics or microbiome panels (e.g., 18 alpha diversity
metrics collapsing onto ~3 principal axes).

## Usage

``` r
type_pca_biplot(
  pc_x = 1L,
  pc_y = 2L,
  center = TRUE,
  scale. = TRUE,
  feature_groups = NULL,
  feature_labels = NULL,
  group_colors = NULL,
  arrow_width = 0.6,
  arrow_length = 0.18,
  label_size = 3,
  label_halo = TRUE,
  crosshair_color = "grey75",
  legend_title = "Category",
  show_variance_subtitle = TRUE,
  seed = 42L
)
```

## Arguments

- pc_x:

  Integer principal component for the x-axis (default 1).

- pc_y:

  Integer principal component for the y-axis (default 2).

- center:

  Logical. Center columns prior to PCA (default `TRUE`).

- scale.:

  Logical. Scale columns to unit variance prior to PCA (default `TRUE`).

- feature_groups:

  Optional named character vector or factor mapping column names to
  categories (e.g., `c(shannon_entropy = "Information", ...)`).
  Alternatively, a character vector aligned with the numeric columns of
  `data`.

- feature_labels:

  Optional named character vector mapping column names to clean display
  labels (e.g., `c(shannon_entropy = "Shannon", ...)`).

- group_colors:

  Optional named color vector for `feature_groups`. If `NULL`, resolves
  from the active
  [`cliplot()`](https://vanhungtran.github.io/cliomicplot/reference/cliplot.md)
  palette (default Okabe-Ito).

- arrow_width:

  Numeric line width for loading arrows (default 0.6).

- arrow_length:

  Numeric arrow head length in cm (default 0.18).

- label_size:

  Numeric font size for repelled feature labels (default 3.0).

- label_halo:

  Logical. If `TRUE` (default), adds a white background halo behind
  repelled text labels for legibility over crossing arrows.

- crosshair_color:

  Color for dashed origin crosshairs (default `"grey75"`).

- legend_title:

  Legend title for feature categories (default `"Category"`).

- show_variance_subtitle:

  Logical. If `TRUE` (default) and no custom subtitle is supplied,
  annotates cumulative variance explained by `pc_x` and `pc_y`.

- seed:

  Integer random seed for deterministic label repulsion (default 42).

## Value

A `cliplot_type` object for use with
[`cliplot`](https://vanhungtran.github.io/cliomicplot/reference/cliplot.md).

## Examples

``` r
if (FALSE) { # \dontrun{
# Compute PCA loading biplot directly from numeric feature matrix
cliplot(iris[, 1:4], type = type_pca_biplot(),
        title = "PCA Loading Biplot: Iris Morphology")
} # }
```
