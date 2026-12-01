# Distributions and Statistical Visualizations

## Overview

Choosing the right distribution plot depends on sample size, skewness,
multimodality, and whether group comparisons require omnibus or post-hoc
testing. `cliomicplot` implements 14 distribution and statistical
visualization types under the single formula grammar
`cliplot(y ~ x | group, data = ...)`:

| Plot Type | Function | Best Used For |
|:---|:---|:---|
| Boxplot + Stats | [`type_boxplot()`](https://vanhungtran.github.io/cliomicplot/reference/type_boxplot.md) | Quartile summaries with raw jitter and Kruskal-Wallis / Wilcoxon tests |
| Pathology Boxplot | [`type_pathology_boxplot()`](https://vanhungtran.github.io/cliomicplot/reference/type_pathology_boxplot.md) | Open L-frame, zero baseline, bold median, mean diamond (*Nature Aging* style) |
| Scatter-Box-Violin | [`type_scatter_box_violin()`](https://vanhungtran.github.io/cliomicplot/reference/type_scatter_box_violin.md) | Simultaneous density, notched IQR, and raw observations (Baranger 2025) |
| Violin Anatomy | [`type_violin()`](https://vanhungtran.github.io/cliomicplot/reference/type_violin.md) | Density shape with interior boxplot, quartiles, mean ± SE, or median ± IQR |
| Split Violin | [`type_split_violin()`](https://vanhungtran.github.io/cliomicplot/reference/type_split_violin.md) | Back-to-back 2-arm comparisons (Treatment vs Placebo) within subgroups |
| CLD Violin-Boxplot | [`type_cld_violin()`](https://vanhungtran.github.io/cliomicplot/reference/type_cld_violin.md) | Multi-group comparisons with Dunn BH-FDR Compact Letter Display badges |
| Raincloud | [`type_raincloud()`](https://vanhungtran.github.io/cliomicplot/reference/type_raincloud.md) | Half-density slab + boxplot + jittered raindrops |
| Ecology Half-Boxed | [`type_ecology_raincloud()`](https://vanhungtran.github.io/cliomicplot/reference/type_ecology_raincloud.md) | 4-sided black frame with mean, 95% CI text, and reference threshold line |
| Ridgeline (Joy) | [`type_ridge()`](https://vanhungtran.github.io/cliomicplot/reference/type_ridge.md) | Comparing ordered distributions across 4–10 cohorts or time points |
| Kernel Density | [`type_density()`](https://vanhungtran.github.io/cliomicplot/reference/type_density.md) | Overlapping smooth probability density curves |
| Histogram | [`type_histogram()`](https://vanhungtran.github.io/cliomicplot/reference/type_histogram.md) | Binned frequency counts with group fills |
| Quantile-Quantile | [`type_qq()`](https://vanhungtran.github.io/cliomicplot/reference/type_qq.md) | Checking Gaussian normality vs heavy tails or right skewness |
| Beeswarm & Jitter | [`type_beeswarm()`](https://vanhungtran.github.io/cliomicplot/reference/type_beeswarm.md), [`type_jitter()`](https://vanhungtran.github.io/cliomicplot/reference/type_jitter.md) | Full observation transparency for small and medium cohorts |
| 2D Kernel Density | [`type_density2d()`](https://vanhungtran.github.io/cliomicplot/reference/type_density2d.md) | Joint bivariate density contours for large omics cohorts |

``` r

library(cliomicplot)
library(ggplot2)
library(patchwork)

set.seed(42)

# Simulated clinical biomarker cohort (n = 180 across 3 disease stages and 2 arms)
df_clin <- data.frame(
  Group = factor(rep(c("Healthy", "Moderate AD", "Severe AD"), each = 60),
                 levels = c("Healthy", "Moderate AD", "Severe AD")),
  Arm   = factor(rep(c("Placebo", "Biologic"), times = 90),
                 levels = c("Placebo", "Biologic")),
  CCL17 = c(
    rnorm(60, 5.2, 0.7),
    c(rnorm(30, 7.8, 0.9), rnorm(30, 6.0, 0.8)),
    c(rnorm(30, 9.5, 1.0), rnorm(30, 6.7, 0.9))
  ),
  IgE = c(
    rlnorm(60, 3.0, 0.5),
    rlnorm(60, 4.3, 0.6),
    rlnorm(60, 5.4, 0.7)
  )
)

# Bundled 5,217-sample gut microbiome alpha diversity dataset
resolve_alpha <- function() {
  p <- system.file("extdata", "microbiome_alpha_diversity.rds", package = "cliomicplot")
  if (nzchar(p) && file.exists(p)) return(p)
  for (cand in c("../inst/extdata/microbiome_alpha_diversity.rds",
                 "inst/extdata/microbiome_alpha_diversity.rds")) {
    if (file.exists(cand)) return(cand)
  }
  stop("microbiome_alpha_diversity.rds not found")
}
alpha_obj <- readRDS(resolve_alpha())
d_alpha   <- alpha_obj$samples
d_alpha   <- d_alpha[!is.na(d_alpha$region) & !is.na(d_alpha$shannon_entropy), ]
```

------------------------------------------------------------------------

## 1. Boxplot Family: Standard, Pathology, and Scatter-Box-Violin

Three boxplot variants trade off compactness against distributional
detail.
[`type_boxplot()`](https://vanhungtran.github.io/cliomicplot/reference/type_boxplot.md)
pairs quartiles with jitter and omnibus testing
(`stat.test = "kruskal.test"`);
[`type_pathology_boxplot()`](https://vanhungtran.github.io/cliomicplot/reference/type_pathology_boxplot.md)
enforces a zero baseline with mean diamonds;
[`type_scatter_box_violin()`](https://vanhungtran.github.io/cliomicplot/reference/type_scatter_box_violin.md)
layers a full violin behind notched quartiles and jittered points.

``` r

p_box <- cliplot(
  CCL17 ~ Group, data = df_clin, by = "Group",
  type = "boxplot", palette = "nature", theme = "nature",
  legend = "none", stat.test = "kruskal.test",
  title = "Boxplot + Kruskal-Wallis", ylab = "Serum CCL17 (log2 pg/mL)"
)

p_path <- cliplot(
  CCL17 ~ Group, data = df_clin,
  type = type_pathology_boxplot(),
  title = "Pathology Boxplot", ylab = "Serum CCL17 (log2 pg/mL)"
)

p_sbv <- cliplot(
  CCL17 ~ Group, data = df_clin,
  type = type_scatter_box_violin(),
  palette = "nature", theme = "nature", legend = "none",
  title = "Scatter-Box-Violin (Baranger 2025)", ylab = "Serum CCL17 (log2 pg/mL)"
)

(p_box | p_path | p_sbv) +
  plot_annotation(tag_levels = "a") &
  theme(plot.tag = element_text(face = "bold", size = 10))
```

![](distributions-statistics_files/figure-html/fig1-boxplots-1.png)

------------------------------------------------------------------------

## 2. Violin Interior Anatomy (`type_violin()`)

[`type_violin()`](https://vanhungtran.github.io/cliomicplot/reference/type_violin.md)
supports four interior summary geometries via the `inner` argument:
`"boxplot"`, `"quartiles"`, `"mean_se"`, and `"median_iqr"`.

``` r

v1 <- cliplot(CCL17 ~ Group, data = df_clin,
              type = type_violin(inner = "boxplot", add_jitter = TRUE),
              palette = "nature", theme = "nature", legend = "none",
              title = 'inner = "boxplot" + jitter', ylab = "CCL17 (log2)")

v2 <- cliplot(CCL17 ~ Group, data = df_clin,
              type = type_violin(inner = "quartiles", add_jitter = FALSE),
              palette = "science", theme = "nature", legend = "none",
              title = 'inner = "quartiles" (25 / 50 / 75%)', ylab = "CCL17 (log2)")

v3 <- cliplot(CCL17 ~ Group, data = df_clin,
              type = type_violin(inner = "mean_se", add_jitter = FALSE),
              palette = "lancet", theme = "nature", legend = "none",
              title = 'inner = "mean_se" (Mean diamond + SE)', ylab = "CCL17 (log2)")

v4 <- cliplot(CCL17 ~ Group, data = df_clin,
              type = type_violin(inner = "median_iqr", add_jitter = FALSE),
              palette = "jco", theme = "nature", legend = "none",
              title = 'inner = "median_iqr" (Median + IQR bar)', ylab = "CCL17 (log2)")

((v1 | v2) / (v3 | v4)) +
  plot_annotation(tag_levels = "a") &
  theme(plot.tag = element_text(face = "bold", size = 10))
```

![](distributions-statistics_files/figure-html/fig2-violin-anatomy-1.png)

------------------------------------------------------------------------

## 3. Split Violins and Dunn Post-Hoc CLD Violins

For two-arm subgroup comparisons,
[`type_split_violin()`](https://vanhungtran.github.io/cliomicplot/reference/type_split_violin.md)
places Placebo and Biologic densities back-to-back within each disease
stage. For multi-group cohorts (\> 2 levels),
[`type_cld_violin()`](https://vanhungtran.github.io/cliomicplot/reference/type_cld_violin.md)
executes Kruskal-Wallis and Dunn’s BH-FDR post-hoc tests automatically
and places Compact Letter Display pill badges above each group.

``` r

p_split <- cliplot(
  CCL17 ~ Group | Arm, data = df_clin,
  type = type_split_violin(inner = "boxplot", box_fill = "white"),
  palette = "nature", theme = "nature",
  title = "Split Violin: Placebo vs Biologic",
  ylab  = "Serum CCL17 (log2 pg/mL)"
)

p_cld <- cliplot(
  shannon_entropy ~ region, data = d_alpha,
  type = type_cld_violin(
    group_colors = c("V1-V3" = "#CC79A7", "V3-V4" = "#009E73", "V4" = "#0072B2",
                     "V5-V6" = "#E69F00", "V6-V8" = "#D55E00"),
    max_points_per_group = 100L,
    cld_y = 7.6
  ),
  theme = "nature",
  title = "CLD Violin: 16S Primer Regions (n = 5,217)",
  subtitle = "Dunn's post-hoc test (BH-FDR, P < 0.05)",
  xlab  = "16S rRNA Region", ylab = "Shannon Entropy (bits)"
)

(p_split | p_cld) +
  plot_layout(widths = c(1, 1.25)) +
  plot_annotation(tag_levels = "a") &
  theme(plot.tag = element_text(face = "bold", size = 10))
```

![](distributions-statistics_files/figure-html/fig3-split-and-cld-1.png)

------------------------------------------------------------------------

## 4. Raincloud and Ecology Half-Boxed Plots

[`type_raincloud()`](https://vanhungtran.github.io/cliomicplot/reference/type_raincloud.md)
combines raw observations, boxplots, and right-sided density slabs.
[`type_ecology_raincloud()`](https://vanhungtran.github.io/cliomicplot/reference/type_ecology_raincloud.md)
adds a 4-sided frame, reference threshold line, mean dot, and per-group
95% confidence interval text.

``` r

p_rain <- cliplot(
  CCL17 ~ Group, data = df_clin,
  type = type_raincloud(),
  palette = "nature", theme = "nature", legend = "none",
  title = "Raincloud Distribution", ylab = "Serum CCL17 (log2 pg/mL)"
)

p_eco <- cliplot(
  CCL17 ~ Group, data = df_clin,
  type = type_ecology_raincloud(
    ref_line = 7.0, stat_param = "\u03bc",
    stat_digits = 2, stat_text_size = 2.7
  ),
  palette = "ecology", theme = "ecology", legend = "none",
  title = "Ecology Half-Boxed Raincloud (95% CI)", ylab = "Serum CCL17 (log2 pg/mL)"
)

(p_rain | p_eco) +
  plot_annotation(tag_levels = "a") &
  theme(plot.tag = element_text(face = "bold", size = 10))
```

![](distributions-statistics_files/figure-html/fig4-rainclouds-1.png)

------------------------------------------------------------------------

## 5. Ridgeline, Kernel Density, Histogram, and 2D Density

Continuous univariate and bivariate density estimators reveal skewness,
modality shifts, and joint structure across large cohorts.

``` r

p_ridge <- cliplot(
  shannon_entropy ~ region, data = d_alpha,
  type = type_ridge(scale = 1.4, alpha = 0.75, quantile_lines = TRUE, quantiles = 2),
  palette = "nature", theme = "nature", legend = "none",
  title = "Ridgeline Plot (Quantile Medians)",
  xlab  = "Shannon Entropy (bits)", ylab = "16S Region"
)

p_dens <- cliplot(
  ~ CCL17 | Group, data = df_clin,
  type = type_density(alpha = 0.35),
  palette = "nature", theme = "nature",
  title = "Overlapping Kernel Density", xlab = "Serum CCL17 (log2 pg/mL)"
)

p_hist <- cliplot(
  ~ CCL17 | Group, data = df_clin,
  type = type_histogram(bins = 24),
  palette = "nature", theme = "nature",
  title = "Grouped Frequency Histogram", xlab = "Serum CCL17 (log2 pg/mL)"
)

p_d2d <- cliplot(
  shannon_entropy ~ observed_features, data = d_alpha[seq_len(1500), ],
  type = type_density2d(bins = 12, alpha = 0.78, show_points = TRUE,
                        point_size = 0.6, point_alpha = 0.20),
  theme = "nature",
  title = "2D Bivariate Kernel Density",
  xlab  = "Observed ASVs", ylab = "Shannon Entropy (bits)"
) + labs(fill = "Density")

((p_ridge | p_dens) / (p_hist | p_d2d)) +
  plot_annotation(tag_levels = "a") &
  theme(plot.tag = element_text(face = "bold", size = 10))
```

![](distributions-statistics_files/figure-html/fig5-densities-1.png)

------------------------------------------------------------------------

## 6. Normality Diagnostics (Q-Q) and Point Clouds (Beeswarm & Jitter)

[`type_qq()`](https://vanhungtran.github.io/cliomicplot/reference/type_qq.md)
compares empirical quantiles against theoretical normal quantiles to
decide between parametric (*t*-test / ANOVA) and rank-based (Wilcoxon /
Kruskal-Wallis) inference.
[`type_beeswarm()`](https://vanhungtran.github.io/cliomicplot/reference/type_beeswarm.md)
and
[`type_jitter()`](https://vanhungtran.github.io/cliomicplot/reference/type_jitter.md)
expose every individual observation without summary abstraction.

``` r

p_qq1 <- cliplot(
  ~ CCL17, data = df_clin,
  type  = type_qq(), theme = "nature",
  title = "Q-Q Diagnostic: Near-Normal (log2 CCL17)",
  xlab  = "Theoretical Normal Quantiles", ylab = "Observed CCL17"
)

p_qq2 <- cliplot(
  ~ IgE, data = df_clin,
  type  = type_qq(), theme = "nature",
  title = "Q-Q Diagnostic: Right-Skewed (Raw IgE)",
  xlab  = "Theoretical Normal Quantiles", ylab = "Observed Total IgE (kU/L)"
)

p_bee <- cliplot(
  CCL17 ~ Group, data = df_clin,
  type = type_beeswarm(point_size = 1.8, point_alpha = 0.80),
  palette = "nature", theme = "nature", legend = "none",
  title = "Beeswarm Point Cloud", ylab = "Serum CCL17 (log2 pg/mL)"
)

p_jit <- cliplot(
  CCL17 ~ Group, data = df_clin, by = "Group",
  type = type_jitter(width = 0.18, alpha = 0.75, size = 2.0),
  palette = "nature", theme = "nature", legend = "none",
  title = "Jitter Strip Plot", ylab = "Serum CCL17 (log2 pg/mL)"
)

((p_qq1 | p_qq2) / (p_bee | p_jit)) +
  plot_annotation(tag_levels = "a") &
  theme(plot.tag = element_text(face = "bold", size = 10))
```

![](distributions-statistics_files/figure-html/fig6-qq-beeswarm-1.png)
