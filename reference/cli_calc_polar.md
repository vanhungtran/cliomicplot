# Compute Three-Way Polar Coordinates for 3D / Radial Volcano Plots

Maps three-class differential expression or omics profiles onto
two-dimensional polar coordinates \\(x, y)\\ plus an omnibus
significance axis \\z = -\log\_{10}(P)\\, assigning each feature to one
of seven volcano3D sectors (`NS`, three single-group axes `A+`, `B+`,
`C+`, and three dual-group overlap sectors `A+B+`, `B+C+`, `A+C+`) with
the canonical RGB-CMY + `grey60` color concept.

## Usage

``` r
cli_calc_polar(
  data = NULL,
  outcome = NULL,
  contrasts = NULL,
  baseline = "Control",
  pcutoff = 0.05,
  fc_cutoff = 0.5,
  method = c("anova", "kruskal"),
  scheme = NULL,
  labs = NULL
)
```

## Arguments

- data:

  Numeric matrix or data.frame of normalized expression/abundance values
  (samples as rows, features as columns; transposed automatically if
  `ncol(data) == length(outcome)` and `nrow(data) != length(outcome)`).
  Required unless `contrasts` is provided.

- outcome:

  Factor or character vector of length equal to the number of samples
  with exactly 3 class levels. Required when `data` is used.

- contrasts:

  Optional named list of 2 or 3 pairwise DEG data.frames (each with
  `log2FC`/`logFC` and `padj`/`pvalue` and gene rownames or a `gene`
  column) sharing a baseline group, e.g.
  `list("AD" = series$ad_vs_hc, "PSO" = series$pso_vs_hc)` with
  `baseline = "Healthy"`. Convenient when starting from pre-computed
  differential expression tables rather than sample-level matrices.

- baseline:

  Character label for the shared reference class when `contrasts` has 2
  elements (default `"Control"`).

- pcutoff:

  Adjusted p-value threshold for sector classification (default `0.05`).

- fc_cutoff:

  Effect-size cutoff (minimum radial z-score or \\\|\log_2\text{FC}\|\\)
  required to leave the `NS` core (default `0.5`).

- method:

  Group-level statistical test when `data` and `outcome` are supplied:
  `"anova"` (default) or `"kruskal"`.

- scheme:

  Character vector of 7 colors corresponding to `NS`, `A+`, `A+B+`,
  `B+`, `B+C+`, `C+`, `A+C+`. Defaults to the volcano3D RGB-CMY + grey60
  scheme:
  `c("grey60", "#E41A1C", "#EEAD0E", "#00CD00", "#00CED1", "#1E90FF", "#9B30FF")`.

- labs:

  Optional character vector of 3 short labels for the 3 classes.

## Value

An object of class `"cli_polar"` containing:

- df:

  Data frame with `gene`, `x`, `y`, `r`, `angle`, `negLogP`, `padj`,
  `sector`, and per-group mean/z-score columns.

- levels:

  Character vector of the 3 class names.

- sector_levels:

  Ordered character vector of the 7 sector names.

- scheme:

  Named character vector of the 7 sector colors.

- axes_df:

  Data frame of the 3 primary axis spoke endpoints.

## References

Goldmann K, Lewis MJ (2020). *volcano3D: 3D Volcano Plots and Polar
Plots for Three-Class Data*. Lewis MJ et al., *Cell Reports*
28(9):2455-2470 (2019).

## Examples

``` r
if (FALSE) { # \dontrun{
# From 2 DEG contrasts against a shared baseline (e.g. Healthy Control)
pol <- cli_calc_polar(
  contrasts = list("AD" = series$ad_vs_hc, "Psoriasis" = series$pso_vs_hc),
  baseline  = "Healthy",
  pcutoff   = 0.01,
  fc_cutoff = 1.0
)
cliplot(data = pol, type = type_volcano_polar(label_top = 3))
} # }
```
