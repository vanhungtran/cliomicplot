# Volcano Plot Type

Creates publication-ready volcano plots for visualizing differential
expression or other omics results. Points are colored by significance
and log2 fold-change thresholds.

## Usage

``` r
type_volcano(
  pval_cutoff = 0.05,
  fc_cutoff = 1,
  point_size = 2.2,
  point_alpha = 0.72,
  label_genes = NULL,
  max_overlaps = 25,
  up_color = NULL,
  down_color = NULL,
  ns_color = "#A8B0BA",
  cutoff_region_alpha = 0.045,
  show_threshold_labels = TRUE,
  color_concept = c("preset", "volcano3d", "significance"),
  label_top = NULL,
  show_counts = FALSE,
  size_by_sig = FALSE,
  force = 2,
  seed = 42
)
```

## Arguments

- pval_cutoff:

  P-value cutoff for significance (default 0.05)

- fc_cutoff:

  Absolute log2 fold-change cutoff (default 1, i.e. 2-fold)

- point_size:

  Point size (default 2.2)

- point_alpha:

  Point transparency (default 0.72)

- label_genes:

  Character vector of gene names to label, or "significant" to label all
  significant genes, or NULL for no labels.

- max_overlaps:

  Maximum overlapping labels for ggrepel (default 25)

- up_color:

  Color for upregulated points (default "red")

- down_color:

  Color for downregulated points (default "blue")

- ns_color:

  Color for non-significant points (default "grey70")

- cutoff_region_alpha:

  Alpha for lightly shaded significant regions.

- show_threshold_labels:

  Add text labels for cutoff lines.

- color_concept:

  Color mapping strategy: `"preset"` (default, resolves journal palette
  Up/Down colors), `"volcano3d"` (uses the high-contrast volcano3D
  RGB-CMY scheme with `grey60` non-significant background), or
  `"significance"` (continuous diverging gradient scaled by signed
  \\-\log\_{10} P\\).

- label_top:

  Optional integer. When `label_genes = NULL` and `label_top` is set
  (e.g. `label_top = 6`), automatically labels the top `label_top`
  up-regulated and top `label_top` down-regulated features ranked by
  \\-\log\_{10}(P) \times \|\log_2\text{FC}\|\\.

- show_counts:

  Logical; if `TRUE`, annotates the upper-right and upper-left corners
  with `Up: n` and `Down: n` counts (default `FALSE`).

- size_by_sig:

  Logical; if `TRUE`, gently scales point size by \\-\log\_{10}(P)\\ for
  significant features (default `FALSE`).

- force:

  Force of repulsion between labels in ggrepel (default 2).

- seed:

  Random seed for reproducible ggrepel layout (default 42).

## Value

A cliplot_type object for use with
[`cliplot`](https://vanhungtran.github.io/cliomicplot/reference/cliplot.md).

## Details

Formula orientation matters. cliplot uses the standard `y ~ x`
convention, and a volcano plot puts log2 fold-change on the x-axis and
significance on the y-axis. Supply the formula as
`-log10(PValue) ~ logFC` (i.e. `y ~ x` with the significance term on the
left). Row names of `data` are used as gene labels. Use an FDR-adjusted
p-value column (e.g. `padj`) for the y term when available, so the
significance threshold reflects multiple-testing control. For
three-group comparisons inspired by volcano3D (Goldmann & Lewis, *Cell
Reports* 2019), see
[`cli_calc_polar`](https://vanhungtran.github.io/cliomicplot/reference/cli_calc_polar.md),
[`type_volcano_polar`](https://vanhungtran.github.io/cliomicplot/reference/type_volcano_polar.md),
and
[`cliplot_volcano3d`](https://vanhungtran.github.io/cliomicplot/reference/cliplot_volcano3d.md).

## Examples

``` r
if (FALSE) { # \dontrun{
# Basic volcano plot (y ~ x: significance ~ fold-change)
cliplot(-log10(padj) ~ logFC, data = deg_results, type = "volcano")

# volcano3D color concept with automatic top-gene labels and counts
cliplot(-log10(padj) ~ logFC, data = deg_results,
        type = type_volcano(color_concept = "volcano3d",
                            label_top = 5, show_counts = TRUE))

# Custom cutoffs
cliplot(-log10(padj) ~ logFC, data = deg_results,
        type = type_volcano(pval_cutoff = 0.01, fc_cutoff = 1.5))
} # }
```
