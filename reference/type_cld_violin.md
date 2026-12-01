# Publication Violin-Boxplot with Dunn CLD Pill Badges

Renders a multi-layer categorical distribution plot combining jittered
subsampled raindrops, a translucent symmetric violin, a crisp white
interior IQR boxplot, and Compact Letter Display (CLD) pill badges
computed from Kruskal-Wallis + Dunn's post-hoc test (BH-FDR adjusted).
Automatically annotates sample sizes `(n = ...)` on x-axis ticks and
omnibus test statistics (\\H\\, \\P\\, \\\eta^2\\) in the caption.

## Usage

``` r
type_cld_violin(
  p_adjust_method = "BH",
  alpha = 0.05,
  max_points_per_group = 120L,
  point_size = 0.8,
  point_alpha = 0.28,
  jitter_width = 0.16,
  violin_alpha = 0.42,
  violin_width = 0.75,
  trim = FALSE,
  box_width = 0.18,
  show_cld = TRUE,
  cld_y = NULL,
  cld_size = 3.3,
  show_n = TRUE,
  show_kw_caption = TRUE,
  show_cld_subtitle = TRUE,
  group_colors = NULL,
  seed = 42L
)
```

## Arguments

- p_adjust_method:

  Multiple-testing correction for Dunn's post-hoc test (default `"BH"`).

- alpha:

  Significance level for CLD letter separation (default 0.05).

- max_points_per_group:

  Maximum jittered points drawn per group to prevent overplotting in
  large cohorts (default 120; set `Inf` for all points).

- point_size:

  Size of background jittered raindrops (default 0.8).

- point_alpha:

  Transparency of jittered raindrops (default 0.28).

- jitter_width:

  Horizontal jitter spread (default 0.16).

- violin_alpha:

  Transparency of violin fill (default 0.42).

- violin_width:

  Width of violin polygons (default 0.75).

- trim:

  Logical. Trim violin tails to data range (default `FALSE`).

- box_width:

  Width of inner white boxplot (default 0.18).

- show_cld:

  Logical. Display CLD pill badges above each group (default `TRUE`).

- cld_y:

  Optional numeric y-position for CLD pill badges. If `NULL`, placed
  automatically above the upper violin extent.

- cld_size:

  Font size of CLD pill badge letters (default 3.3).

- show_n:

  Logical. Append `(n = ...)` to x-axis category labels (default
  `TRUE`).

- show_kw_caption:

  Logical. If `TRUE` (default) and no custom caption is supplied,
  formats Kruskal-Wallis \\H\\, df, \\P\\, and \\\eta^2\\.

- show_cld_subtitle:

  Logical. If `TRUE` (default) and no custom subtitle is supplied,
  explains the Dunn CLD letter convention.

- group_colors:

  Optional named color vector overriding the palette.

- seed:

  Random seed for deterministic jitter and subsampling (default 42).

## Value

A `cliplot_type` object for use with
[`cliplot`](https://vanhungtran.github.io/cliomicplot/reference/cliplot.md).

## Examples

``` r
if (FALSE) { # \dontrun{
cliplot(Sepal.Length ~ Species, data = iris,
        type = type_cld_violin(),
        title = "Sepal Length Across Iris Species")
} # }
```
