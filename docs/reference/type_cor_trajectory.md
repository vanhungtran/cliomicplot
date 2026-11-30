# Longitudinal Correlation Trajectory Plot Type

Visualizes the evolution of bivariate correlation (Pearson \\r\\ or
Spearman \\\rho\\) across longitudinal study visits, clinical
milestones, or experimental time courses. Calculates exact Fisher
\\z\\-transformed confidence intervals (Fisher 1921; Bonett & Wright
2000) and evaluates whether biomarker-endpoint co-regulation changes or
decouples under therapy.

## Usage

``` r
type_cor_trajectory(
  method = c("pearson", "spearman"),
  conf_level = 0.95,
  show_ci = TRUE,
  ci_type = c("errorbar", "ribbon", "both"),
  errorbar_width = 0.15,
  errorbar_lwd = 0.85,
  ribbon_alpha = 0.18,
  point_size = 3.4,
  point_shape = 21,
  point_fill = "white",
  line_width = 1,
  line_type = "solid",
  dodge = 0.15,
  show_p = TRUE,
  show_r = TRUE,
  ref_line = 0,
  ref_line_color = "grey60",
  ref_line_type = "dashed",
  y_limits = c(-1, 1),
  xlab = "Study Visit / Timeline",
  ylab = NULL,
  label_size = 2.8
)
```

## Arguments

- method:

  Character correlation metric: `"pearson"` (default) or `"spearman"`.

- conf_level:

  Numeric confidence level for Fisher \\z\\ intervals (default 0.95).

- show_ci:

  Logical. If TRUE (default), displays confidence intervals.

- ci_type:

  Type of confidence interval display: `"errorbar"` (default),
  `"ribbon"`, or `"both"`.

- errorbar_width:

  Numeric width of confidence interval crossbars (default 0.15).

- errorbar_lwd:

  Numeric line width of error bars (default 0.85).

- ribbon_alpha:

  Numeric transparency for confidence interval shaded ribbons (default
  0.18).

- point_size:

  Numeric size of trajectory points (default 3.4).

- point_shape:

  Numeric point shape (default 21, filled circle).

- point_fill:

  Character fill color for points (default `"white"`).

- line_width:

  Numeric width of connecting trajectory lines (default 1.0).

- line_type:

  Line type for trajectory lines (default `"solid"`).

- dodge:

  Numeric dodging width between multiple groups (default 0.15).

- show_p:

  Logical. If TRUE (default), displays formatted p-values.

- show_r:

  Logical. If TRUE (default), displays correlation coefficient values.

- ref_line:

  Numeric y-intercept for reference line (default 0, or NULL to omit).

- ref_line_color:

  Color for reference line (default `"grey60"`).

- ref_line_type:

  Line type for reference line (default `"dashed"`).

- y_limits:

  Numeric vector of length 2 specifying y-axis limits (default
  `c(-1, 1)`).

- xlab:

  Character x-axis label (default `"Study Visit / Timeline"`).

- ylab:

  Character y-axis label (default `"Correlation Coefficient (r)"`).

- label_size:

  Font size for correlation text annotations (default 2.8).

## Value

A `cliplot_type` object for use with
[`cliplot`](https://vanhungtran.github.io/cliomicplot/reference/cliplot.md).

## Examples

``` r
if (FALSE) { # \dontrun{
# From raw patient-level longitudinal data:
cliplot(TumorBurden ~ ctDNA | Visit, data = df_long,
        type = type_cor_trajectory(method = "pearson"))

# Comparing correlation trajectories across treatment arms:
cliplot(Score ~ Biomarker | Visit, data = df_trial,
        by = "Treatment",
        type = type_cor_trajectory(ci_type = "both"))
} # }
```
