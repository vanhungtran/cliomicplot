# Microbiome Alpha Diversity Meta-Analysis: Publication Figure Suite

## Overview

This vignette reproduces a 7-figure publication suite from a
meta-analysis of 18 alpha diversity metrics across 5,217 human gut
microbiome samples from 15 public 16S rRNA cohorts spanning five
hypervariable primer regions (`V1-V3`, `V3-V4`, `V4`, `V5-V6`, `V6-V8`),
paired with a 68-publication literature survey (source dataset: MauroIb,
BSD-3-Clause, bundled in `inst/extdata/microbiome_alpha_diversity.rds`).

Each figure uses `cliomicplot` primitives and Okabe-Ito colorblind-safe
palettes:

- **Figure 1**: Multi-metric faceted raincloud distributions and 16S
  region ridgelines.
- **Figure 2**: Feature redundancy via
  [`type_pca_biplot()`](https://vanhungtran.github.io/cliomicplot/reference/type_pca_biplot.md)
  and vertical Spearman
  [`type_dendrogram()`](https://vanhungtran.github.io/cliomicplot/reference/type_dendrogram.md).
- **Figure 3**: ASV-to-singleton linear scaling and per-subgroup $`R^2`$
  distribution.
- **Figure 4**: 16S primer region stratification via
  [`type_cld_violin()`](https://vanhungtran.github.io/cliomicplot/reference/type_cld_violin.md)
  (Kruskal-Wallis + Dunn’s BH-FDR CLD pill badges).
- **Figure 5**: Hierarchically clustered 18x18 Spearman correlation
  matrix via
  [`type_correlation()`](https://vanhungtran.github.io/cliomicplot/reference/type_correlation.md).
- **Figure 6**: Literature adoption frequency across 68 gut microbiome
  studies.
- **Figure S1**: 2x2 publication synthesis composite (`patchwork`).

``` r

library(cliomicplot)
library(ggplot2)
library(patchwork)
library(scales)

resolve_alpha <- function() {
  p <- system.file("extdata", "microbiome_alpha_diversity.rds", package = "cliomicplot")
  if (nzchar(p) && file.exists(p)) return(p)
  for (cand in c("../inst/extdata/microbiome_alpha_diversity.rds",
                 "inst/extdata/microbiome_alpha_diversity.rds")) {
    if (file.exists(cand)) return(cand)
  }
  stop("microbiome_alpha_diversity.rds not found")
}

alpha_obj     <- readRDS(resolve_alpha())
d             <- alpha_obj$samples
lit           <- alpha_obj$literature
METRICS       <- alpha_obj$metrics
METRIC_LABELS <- alpha_obj$metric_labels
METRIC_CATS   <- alpha_obj$metric_categories

cat_pal <- c(
  "Abundance"          = "#0072B2",
  "Dominance"          = "#D55E00",
  "Information"        = "#009E73",
  "Phylogenetic/Other" = "#E69F00"
)

region_pal <- c(
  "V1-V3" = "#CC79A7",
  "V3-V4" = "#009E73",
  "V4"    = "#0072B2",
  "V5-V6" = "#E69F00",
  "V6-V8" = "#D55E00"
)
```

------------------------------------------------------------------------

## Figure 1: Alpha Diversity Distributions and 16S Region Stratification

Panel **a** shows six canonical alpha diversity metrics on independent
scales using jittered raindrops (left), white IQR boxplots (center), and
normalized half-violin density slabs (right). Panel **b** stratifies
Shannon entropy across the five 16S rRNA hypervariable regions with
white median lines (Kruskal-Wallis $`H = 443.4`$,
$`P = 1.17 \times 10^{-94}`$).

``` r

key_metrics <- c("observed_features", "chao1", "faith_pd",
                 "shannon_entropy", "pielou_evenness", "simpson")

key_labels <- c(
  observed_features = "Observed ASVs (Richness)",
  chao1             = "Chao1 Estimator",
  faith_pd          = "Faith's PD (Phylogenetic)",
  shannon_entropy   = "Shannon Entropy (bits)",
  pielou_evenness   = "Pielou's Evenness (J')",
  simpson           = "Simpson Index (1 - D)"
)

long_list <- lapply(key_metrics, function(m) {
  vals <- d[[m]]
  keep <- !is.na(vals)
  data.frame(
    region   = d$region[keep],
    metric   = m,
    value    = vals[keep],
    label    = factor(key_labels[[m]], levels = unname(key_labels)),
    category = factor(METRIC_CATS[[m]], levels = names(cat_pal)),
    stringsAsFactors = FALSE
  )
})
metrics_sub <- do.call(rbind, long_list)

set.seed(42)
pts_sub <- do.call(rbind, lapply(split(metrics_sub, metrics_sub$label), function(ch) {
  ch[sample.int(nrow(ch), min(80L, nrow(ch))), , drop = FALSE]
}))

p1_facets <- ggplot(metrics_sub, aes(y = value)) +
  geom_point(
    data = pts_sub, aes(x = 0.80, color = category),
    position = position_jitter(width = 0.05, seed = 42),
    size = 0.7, alpha = 0.35, stroke = 0, show.legend = FALSE
  ) +
  geom_boxplot(
    aes(x = 1.0), width = 0.14, fill = "white", color = "grey20",
    outlier.shape = NA, linewidth = 0.4, alpha = 0.95
  ) +
  ggdist::stat_halfeye(
    aes(x = 1.0, fill = category), side = "right", justification = -0.15,
    width = 0.55, .width = 0, normalize = "panels", alpha = 0.80,
    color = "grey35", linewidth = 0.3, point_colour = NA
  ) +
  facet_wrap(~ label, scales = "free_y", ncol = 3) +
  scale_fill_manual(values = cat_pal) +
  scale_color_manual(values = cat_pal) +
  scale_x_continuous(limits = c(0.7, 1.7), breaks = NULL) +
  labs(
    title    = "Alpha Diversity Metric Distributions across 5,217 Gut Microbiome Samples",
    subtitle = "Canonical metrics on unconstrained scales (sample points, IQR boxplot, and density slab)",
    x = NULL, y = "Metric Value", fill = "Diversity Category"
  ) +
  theme_cli_nature(base_size = 9) +
  theme(
    strip.text       = element_text(face = "bold", size = 8.5),
    strip.background = element_rect(fill = "grey95", color = "grey80", linewidth = 0.3),
    panel.spacing    = unit(10, "pt"),
    legend.position  = "top"
  )

d_shan <- d[!is.na(d$region) & !is.na(d$shannon_entropy), ]
reg_n  <- table(d_shan$region)
reg_lbl <- setNames(
  sprintf("%s (n = %s)", names(region_pal), comma(as.numeric(reg_n[names(region_pal)]))),
  names(region_pal)
)
d_shan$region_n <- factor(reg_lbl[as.character(d_shan$region)], levels = rev(unname(reg_lbl)))

p1_shannon <- ggplot(d_shan, aes(x = shannon_entropy, y = region_n, fill = region)) +
  ggridges::geom_density_ridges(
    scale = 1.35, alpha = 0.75, color = "white", linewidth = 0.4,
    quantile_lines = TRUE, quantiles = 2, rel_min_height = 0.01
  ) +
  scale_fill_manual(values = region_pal, guide = "none") +
  scale_x_continuous(limits = c(0, 7.5), breaks = 0:7) +
  labs(
    title    = "Shannon Entropy Stratification across 16S rRNA Primer Regions",
    subtitle = "White lines denote regional medians. Kruskal-Wallis H = 443.4, P = 1.17 \u00d7 10\u207b\u2079\u2074 (highest in V1-V3 and V6-V8)",
    x = "Shannon Entropy (bits)", y = "16S Hypervariable Region"
  ) +
  theme_cli_nature(base_size = 9)

(p1_facets / p1_shannon) +
  plot_layout(heights = c(1.3, 0.8)) +
  plot_annotation(tag_levels = "a") &
  theme(plot.tag = element_text(face = "bold", size = 10))
```

![](microbiome-alpha-diversity_files/figure-html/fig1-diversity-landscape-1.png)

------------------------------------------------------------------------

## Figure 2: Metric Redundancy (PCA Biplot and Hierarchical Dendrogram)

Eighteen alpha diversity indices collapse onto two principal components
explaining 83.1% of total variance (`PC1 = 61.3%`, `PC2 = 21.8%`).
Ward.D2 hierarchical clustering on Spearman distance ($`1 - |r|`$)
partitions the 18 indices into three clusters matching richness,
evenness/dominance, and phylogenetic/rare-taxa axes.

``` r

metric_df <- stats::na.omit(d[, METRICS])

p2_pca <- cliplot(
  metric_df,
  type = type_pca_biplot(
    feature_groups = METRIC_CATS,
    feature_labels = METRIC_LABELS,
    group_colors   = cat_pal,
    legend_title   = "Diversity Category",
    label_size     = 2.9
  ),
  theme = "nature",
  title = "PCA Biplot: 18 Alpha Diversity Metrics Collapse to ~3 Dimensions"
)

p2_dendro <- cliplot(
  metric_df,
  type = type_dendrogram(
    dist_method   = "spearman",
    hclust_method = "ward.D2",
    orientation   = "vertical",
    leaf_groups   = METRIC_CATS,
    leaf_labels   = METRIC_LABELS,
    leaf_colors   = cat_pal,
    linewidth     = 0.45,
    leaf_size     = 2.8
  ),
  theme    = "nature",
  title    = "Hierarchical Clustering: 3 Metric Clusters (Silhouette-Optimal)",
  subtitle = "Distance = 1 - |Spearman r|, Ward.D2 agglomeration (Metric leaves colored by category)"
)

(p2_pca / p2_dendro) +
  plot_layout(heights = c(1, 0.78)) +
  plot_annotation(tag_levels = "a") &
  theme(plot.tag = element_text(face = "bold", size = 10))
```

![](microbiome-alpha-diversity_files/figure-html/fig2-metric-redundancy-1.png)

------------------------------------------------------------------------

## Figure 3: Observed ASVs vs Singletons Linear Scaling

Across 15 gut cohorts ($`r = 0.342`$ pooled), singleton counts scale
linearly with observed ASVs within every subgroup (36 dataset subgroups,
median $`R^2 = 0.463`$).

``` r

r2_rows <- lapply(unique(d$dataset), function(ds) {
  sub <- d[d$dataset == ds & !is.na(d$observed_features) & !is.na(d$singles), ]
  if (nrow(sub) < 5L) return(NULL)
  fit <- stats::lm(singles ~ observed_features, data = sub)
  s   <- summary(fit)
  se  <- s$coefficients[2, 2]
  if (is.na(se) || !is.finite(se) || se <= 0) return(NULL)
  data.frame(dataset = ds, slope = unname(stats::coef(fit)[2]), se = se, r2 = s$r.squared)
})
meta_df <- do.call(rbind, r2_rows)
med_r2  <- stats::median(meta_df$r2)
r_pool  <- stats::cor(d$observed_features, d$singles, use = "complete.obs")

set.seed(42)
sub_pts <- d[!is.na(d$region) & !is.na(d$observed_features) & !is.na(d$singles), ]
sub_pts <- sub_pts[sample.int(nrow(sub_pts), min(2000L, nrow(sub_pts))), ]

p3_scatter <- ggplot(sub_pts, aes(x = observed_features, y = singles)) +
  geom_point(aes(color = region), size = 0.9, alpha = 0.35, stroke = 0) +
  geom_smooth(method = "lm", color = "#D55E00", fill = "#D55E00", alpha = 0.15, linewidth = 0.8) +
  scale_color_manual(values = region_pal) +
  labs(
    title    = "Linear Invariance of Observed ASVs vs Singletons",
    subtitle = sprintf("Overall Pearson r = %.3f across 15 gut cohorts", r_pool),
    x = "Observed Features (ASVs)", y = "Singletons", color = "16S Region"
  ) +
  theme_cli_nature(base_size = 9)

p3_r2 <- ggplot(meta_df, aes(x = r2)) +
  geom_histogram(binwidth = 0.05, fill = "#0072B2", alpha = 0.85, color = "white") +
  geom_vline(xintercept = med_r2, linetype = "dashed", color = "#D55E00", linewidth = 0.8) +
  annotate("text", x = med_r2 + 0.025, y = Inf,
           label = sprintf("Median R\u00b2 = %.3f", med_r2),
           vjust = 2, hjust = 0, size = 3.0, color = "#D55E00", fontface = "bold") +
  labs(
    title    = sprintf("Goodness-of-Fit (R\u00b2) Distribution across %d Dataset Subgroups", nrow(meta_df)),
    subtitle = "Linear regression models of ASV count vs singletons (all p < 0.05)",
    x = expression(R^2), y = "Count"
  ) +
  theme_cli_nature(base_size = 9)

(p3_scatter / p3_r2) +
  plot_layout(heights = c(1, 0.62)) +
  plot_annotation(tag_levels = "a") &
  theme(plot.tag = element_text(face = "bold", size = 10))
```

![](microbiome-alpha-diversity_files/figure-html/fig3-asv-singleton-1.png)

------------------------------------------------------------------------

## Figure 4: 16S Hypervariable Region Effects (`type_cld_violin()`)

[`type_cld_violin()`](https://vanhungtran.github.io/cliomicplot/reference/type_cld_violin.md)
runs Kruskal-Wallis and tie-corrected Dunn’s post-hoc comparisons
(BH-FDR adjusted, $`\alpha = 0.05`$) automatically, placing Compact
Letter Display (CLD) pill badges above each region.

``` r

p4_region <- cliplot(
  shannon_entropy ~ region,
  data = d,
  type = type_cld_violin(
    group_colors         = region_pal,
    max_points_per_group = 120L,
    cld_y                = 7.6
  ),
  theme = "nature",
  title = "Shannon Entropy Stratified by 16S rRNA Hypervariable Region",
  xlab  = "16S rRNA Hypervariable Primer Region",
  ylab  = "Shannon Entropy (bits)"
)

p4_region
```

![](microbiome-alpha-diversity_files/figure-html/fig4-region-effects-1.png)

------------------------------------------------------------------------

## Figure 5: Clustered 18x18 Spearman Correlation Heatmap (`type_correlation()`)

[`type_correlation()`](https://vanhungtran.github.io/cliomicplot/reference/type_correlation.md)
clusters the 18 metrics using Ward.D2 agglomeration on $`1 - |r|`$
(`cluster = TRUE`, `cluster_abs = TRUE`) and renders high-contrast
white/dark numeric labels.

``` r

cor_input <- metric_df
colnames(cor_input) <- unname(METRIC_LABELS[METRICS])

cliplot(
  cor_input,
  type = type_correlation(
    method            = "spearman",
    type              = "full",
    cluster           = TRUE,
    cluster_abs       = TRUE,
    hclust_method     = "ward.D2",
    show_diag         = TRUE,
    show_stars        = FALSE,
    add_coef          = TRUE,
    coef_size         = 2.3,
    color_low         = "#2166AC",
    color_mid         = "#F7F7F7",
    color_high        = "#B2182B",
    axis_text_size    = 7.8,
    tile_border_width = 0.4,
    legend_title      = "Spearman r"
  ),
  theme    = "nature",
  title    = "Alpha Diversity Metric Correlation Matrix (Spearman r)",
  subtitle = "Hierarchically clustered (Ward.D2). All pairs significant at FDR q < 0.05\nexcept ENSPIE-Robbins, Heip-Robbins, and Robbins-Simpson (P > 0.05)."
)
```

![](microbiome-alpha-diversity_files/figure-html/fig5-correlation-heatmap-1.png)

------------------------------------------------------------------------

## Figure 6: Literature Citation Frequency Across 68 Gut Microbiome Studies

``` r

lit$metric <- factor(lit$metric, levels = rev(lit$metric))

p5_usage <- ggplot(lit, aes(x = metric, y = papers)) +
  geom_col(fill = "#0072B2", alpha = 0.88, width = 0.65) +
  geom_text(aes(label = papers), hjust = -0.25, size = 2.9, color = "black", fontface = "bold") +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(
    title    = "Alpha Diversity Metric Citation Frequency in Gut Microbiome Studies",
    subtitle = "Systematic literature survey across 68 peer-reviewed publications",
    x = NULL, y = "Number of Publications"
  ) +
  theme_cli_nature(base_size = 9)

p5_usage
```

![](microbiome-alpha-diversity_files/figure-html/fig6-literature-usage-1.png)

------------------------------------------------------------------------

## Figure S1: Multi-Panel Synthesis Composite

``` r

p_a <- p2_pca +
  labs(title = "Metric Redundancy (PCA)", subtitle = "PC1 (61.3%) + PC2 (21.8%) = 83.1% variance") +
  theme(legend.position = "none", plot.title = element_text(size = 9, face = "bold"))

p_b <- p3_scatter +
  labs(title = "ASV-Singleton Invariance", subtitle = sprintf("Overall Pearson r = %.3f", r_pool)) +
  theme(legend.position = "none", plot.title = element_text(size = 9, face = "bold"))

p_c <- p4_region +
  scale_x_discrete(labels = names(region_pal)) +
  labs(title = "16S Hypervariable Region Divergence",
       subtitle = "Dunn's post-hoc test (BH-FDR, P < 0.05)", caption = NULL) +
  theme(plot.title = element_text(size = 9, face = "bold"),
        axis.text.x = element_text(size = 7.5))

p_d <- p5_usage +
  labs(title = "Literature Metric Adoption", subtitle = "Survey across 68 gut microbiome papers") +
  theme(plot.title = element_text(size = 9, face = "bold"))

((p_a | p_b) / (p_c | p_d)) +
  plot_annotation(
    title      = "Alpha Diversity Meta-Analysis of 15 Gut Microbiome Datasets (5,217 Samples)",
    tag_levels = "a"
  ) &
  theme(plot.tag = element_text(face = "bold", size = 10.5))
```

![](microbiome-alpha-diversity_files/figure-html/figS1-synthesis-1.png)
