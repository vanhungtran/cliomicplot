# cliomicplot

# **cliomicplot** _(*Publication-Ready Clinical & Multi-Omics Visualizations*)

One-line formula grammar (`y ~ x | group`) for publication-grade
clinical trial, single-cell, microbiome, proteomics, and systems biology
figures in R. Built on `ggplot2` with Nature, Science, Cell, NEJM, and
Lancet presets, built-in hypothesis testing, and automated SciFig QA
checks.

Read the full 25-chapter online handbook: **[Clinical and Omics Data
Visualization in R with
cliomicplot](https://vanhungtran.github.io/cliomicplot_book/)**

------------------------------------------------------------------------

## Publication Figure Showcase

Click any figure to open the high-resolution interactive zoom lightbox.
Every plot below is reproduced directly from R code in the package
vignettes and online handbook.

Microbiome Alpha Diversity Meta-Analysis (5,217 Gut Samples, 15 Cohorts)

Microbiome & Biostatistics

![Microbiome Alpha Diversity Meta-Analysis Synthesis
Panel](reference/figures/hero_alpha_synthesis.png)

2×2 publication composite combining
[`type_pca_biplot()`](https://vanhungtran.github.io/cliomicplot/reference/type_pca_biplot.md)
(18 diversity indices collapsing to 83.1% variance), ASV–singleton OLS
invariance,
[`type_cld_violin()`](https://vanhungtran.github.io/cliomicplot/reference/type_cld_violin.md)
(Kruskal-Wallis + Dunn BH-FDR CLD pill badges across 16S primer
regions), and a 68-study literature survey. [View full vignette
→](https://vanhungtran.github.io/cliomicplot/articles/microbiome-alpha-diversity.md)

Multi-Arm Trial Trajectory with 95% CIs

Clinical Trials

![Multi-Arm Clinical Trial Trajectory with 95% CIs and Pairwise
Testing](reference/figures/hero_clinical_trajectory.png)

`type_trajectory(stat.test = “t.test”, stat.ci = TRUE, errorbar = “ci”, show_ci = TRUE)`
overlays patient spaghetti paths, 95% CI ribbons, Student’s *t*
crossbars, and visit-wise *P*-values with difference CIs. [Oncology
vignette
→](https://vanhungtran.github.io/cliomicplot/articles/oncology.md)

RECIST 1.1 Waterfall & Swimmer Composite

Oncology

![Phase II Oncology RECIST Waterfall and Swimmer
Composite](reference/figures/hero_oncology_recist.png)

Best target-lesion percentage change
([`type_waterfall()`](https://vanhungtran.github.io/cliomicplot/reference/type_waterfall.md)
with PR −30% / PD +20% thresholds) paired with patient-level response
timelines and ongoing therapy indicators
([`type_swimmer()`](https://vanhungtran.github.io/cliomicplot/reference/type_swimmer.md)).
[Oncology vignette
→](https://vanhungtran.github.io/cliomicplot/articles/oncology.md)

Multi-Contrast Transcriptomics Differential Expression (NCBI GEO
GSE121212)

Bulk RNA-seq

![4-Panel Transcriptomics Volcano
Composite](reference/figures/hero_volcano_composite.png)

Four-contrast Nature-style composite generated with
[`type_volcano()`](https://vanhungtran.github.io/cliomicplot/reference/type_volcano.md)
comparing atopic dermatitis vs healthy skin, psoriasis vs healthy skin,
head-to-head AD vs psoriasis, and longitudinal treatment normalization.
[Volcano vignette
→](https://vanhungtran.github.io/cliomicplot/articles/volcano-plot.md)

Coupled 4-Corner Environmental Network

Systems Biology

![Coupled 4-Corner Environmental and Microbiome
Network](reference/figures/hero_env_network.png)

Central modular microbiome co-occurrence network linked via Mantel and
Spearman edges to four peripheral triangular correlation matrices
([`cliplot_env_network()`](https://vanhungtran.github.io/cliomicplot/reference/cliplot_env_network.md)).
[Coupled networks vignette
→](https://vanhungtran.github.io/cliomicplot/articles/coupled-networks.md)

Clustered 18×18 Spearman Correlation Matrix

Multi-Metric Omics

![Clustered 18x18 Spearman Correlation
Matrix](reference/figures/hero_alpha_corr.png)

Ward.D2 hierarchically clustered correlation matrix
(`type_correlation(cluster = TRUE, cluster_abs = TRUE)`) with automatic
white/charcoal numeric text contrast. [Alpha diversity vignette
→](https://vanhungtran.github.io/cliomicplot/articles/microbiome-alpha-diversity.md)

Single-Nucleus RNA-seq Atlas (35,151 Liver Nuclei, 9 Cell Types)

Single-Cell Atlas

![Single-Nucleus RNA-seq Multi-Panel
Atlas](reference/figures/hero_snrna_atlas.png)

Six-panel reproduction figure from GSE291616 pairing UMAP embeddings,
canonical marker dot plots, treatment-group stratification, sample
composition bars, barcode-rank curves, and QC filtration cascades.
[Multi-omics reproduction vignette
→](https://vanhungtran.github.io/cliomicplot/articles/reproduce-nature-metabolism-microplastics.md)

Targeted Liver Lipidomics 5-Panel Remodeling & Audit

Lipidomics & Reproducibility

![Targeted Liver Lipidomics 5-Panel
Composite](reference/figures/hero_lipidomics.png)

Five-panel composite integrating 19 lipid class log2 fold-changes,
double-bond index (DBI) shifts, individual liver boxplots, species-level
profiles, and a published-claim reproducibility audit (ST003776).
[Multi-omics reproduction vignette
→](https://vanhungtran.github.io/cliomicplot/articles/reproduce-nature-metabolism-microplastics.md)

------------------------------------------------------------------------

## Quick Start

``` r

# install.packages("remotes")
# remotes::install_github("vanhungtran/cliomicplot")
library(cliomicplot)

# One line = a publication-ready figure
cliplot(Surv(time, status) ~ sex, data = lung,
        type = "km", theme = "nejm", palette = "jama",
        title = "**Overall Survival** by Sex") +
  cli_markdown()
```

That’s it. No
[`ggplot()`](https://ggplot2.tidyverse.org/reference/ggplot.html)
boilerplate, no manual
[`theme()`](https://ggplot2.tidyverse.org/reference/theme.html)
tweaking, no
[`ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html) dance.

------------------------------------------------------------------------

## Why cliomicplot?

**Raw ggplot2** for a grouped boxplot with stats:

``` r

library(ggplot2)
library(ggpubr)
ggplot(ToothGrowth, aes(dose, len, fill = factor(dose))) +
  geom_boxplot() +
  stat_compare_means(method = "t.test", label = "p.format") +
  scale_fill_jco() +
  theme_classic() +
  labs(title = "Tooth Length by Dose", x = "Dose (mg)", y = "Length (mm)") +
  theme(legend.position = "none")
```

**cliomicplot:**

``` r

cliplot(len ~ dose, data = ToothGrowth,
        type = "boxplot", palette = "jco",
        stat.test = "t.test", title = "Tooth Length by Dose")
```

> **~80% less code.** Formula interface, auto-legends, journal themes,
> and statistical annotations built in.

| What you get for free | Base ggplot2 | cliomicplot |
|----|----|----|
| Formula interface (`y ~ x \| group`) | — | ✅ |
| Auto-legend + auto-facet | Manual | ✅ |
| Statistical annotations | Needs `ggpubr` | ✅ Built-in |
| Journal themes (Nature, NEJM, etc.) | Manual tweaking | ✅ `theme = "nejm"` |
| 55+ colorblind-safe palettes | Manual selection | ✅ `palette = "jco"` |
| Markdown in titles/labels | Needs `ggtext` | ✅ [`cli_markdown()`](https://vanhungtran.github.io/cliomicplot/reference/cli_markdown.md) |
| Save to file | Separate [`ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html) | ✅ `file = "plot.pdf"` |
| Persistent global theme | [`theme_set()`](https://ggplot2.tidyverse.org/reference/get_theme.html) | ✅ `clitheme("nature")` |

------------------------------------------------------------------------

## Installation

``` r

# From GitHub
remotes::install_github("vanhungtran/cliomicplot")

# Dependencies (installed automatically, but pre-install if needed)
install.packages(c("ggplot2", "scales", "survival", "reshape2", "ggrepel", "ggtext"))

# Optional: richer heatmaps (ComplexHeatmap) and extended survival plotting (survminer)
install.packages(c("ComplexHeatmap", "survminer", "ggpubr", "patchwork"))
```

------------------------------------------------------------------------

## The Formula API

cliomicplot uses `y ~ x | group` — the same convention you already know.

| Formula                      | What it does                       |
|------------------------------|------------------------------------|
| `y ~ x`                      | y vs. x (scatter/line)             |
| `y ~ x \| group`             | Grouped, auto-legend, auto-palette |
| `~ x \| group`               | One-sided distributional plot      |
| `Surv(time, status) ~ group` | Kaplan-Meier survival              |
| `HR ~ Variable \| Subgroup`  | Forest plot                        |

**All arguments in one call:**

| Argument | Purpose | Example |
|----|----|----|
| `type` | Plot type | `"boxplot"`, `type_km(risk_table = TRUE)` |
| `palette` | Color palette | `"jco"`, `"nejm"`, `"cosmic"` |
| `theme` | Theme | `"nature"`, `"dark"`, `"broadsheet"` |
| `facet` | Faceting formula | `facet = ~ dose` |
| `stat.test` | Statistical test | `"wilcox.test"`, `"anova"` |
| `file` | Save to file | `"figure1.pdf"` |
| `width`, `height` | Output dimensions | `width = 8`, `height = 6` |

### Global Defaults: `clipar()`

Set defaults for all plots — like
[`par()`](https://rdrr.io/r/graphics/par.html) for base R:

``` r

clipar(palette.qualitative = "nejm", stat.test = "wilcox.test",
       file.width = 8, file.height = 6, file.res = 600)

clipar("palette.qualitative")  # query a single parameter
# [1] "nejm"
```

------------------------------------------------------------------------

## Gallery

Every figure is a single
[`cliplot()`](https://vanhungtran.github.io/cliomicplot/reference/cliplot.md)
call. Click any image to enlarge.

### Clinical Oncology — 7 Lines of Code

``` r

library(cliomicplot)
library(survival)
clitheme("nejm")

# 1. Kaplan-Meier survival with risk table
cliplot(Surv(time, status) ~ sex, data = lung,
        type = type_km(risk_table = TRUE, pval = TRUE, conf_int = TRUE))

# 2. Forest plot from Cox model
cliplot(HR ~ Variable, data = cox_results, type = "forest")

# 3. Waterfall — tumor response
cliplot(BestChange ~ Patient, data = imtrial,
        type = type_waterfall(show_labels = TRUE))

# 4. Swimmer — patient timelines
cliplot(Duration ~ Patient, data = imtrial,
        type = type_swimmer(bar_fill = "BestResp", event_times = events_df))
```

|  |  |  |  |
|:--:|:--:|:--:|:--:|
| **Kaplan-Meier** | **Forest Plot** | **Waterfall** | **Swimmer** |
| [![KM](reference/figures/km.png)](https://vanhungtran.github.io/cliomicplot/man/figures/km.png) | [![Forest](reference/figures/forest.png)](https://vanhungtran.github.io/cliomicplot/man/figures/forest.png) | [![Waterfall](reference/figures/waterfall.png)](https://vanhungtran.github.io/cliomicplot/man/figures/waterfall.png) | [![Swimmer](reference/figures/swimmer.png)](https://vanhungtran.github.io/cliomicplot/man/figures/swimmer.png) |

### Clinical Trials & Cohort Studies (Journal Archetypes)

New clinical visualization archetypes adhering to Nature, Cell, and
Science reporting standards and real-world clinical cohort figures:

``` r

# 1. Minimal Clinically Important Difference (MCID) Dumbbell (Archetype 1)
# Compare observed effect sizes vs validated MCID threshold
cliplot(Estimate ~ Endpoint, data = mcid_df,
        type = type_mcid(mcid = "MCID", n_treated = "N"))

# 2. Longitudinal Trajectory with Clinical Severity Bands (Archetype 4)
# Spaghetti paths + bold mixed-model mean + shaded Mild/Moderate/Severe bands
cliplot(Score ~ Visit | Patient, data = longitudinal_df,
        type = type_trajectory(show_mean = TRUE, show_n = TRUE))

# 3. Kaplan-Meier with Cumulative Incidence & Landmark Milestones (Archetype 5)
# Zero external dependencies; exact percentages at 6mo, 1y, 2y callouts
cliplot(Surv(time, status) ~ sex, data = lung,
        type = type_km(cumulative_incidence = TRUE, milestones = c(180, 365, 730)))

# 4. Swimmer Plot with Ongoing Indicators (Archetype 13)
# Ongoing therapy arrowheads at bar ends + RECIST event milestones
cliplot(Duration ~ Patient, data = pt_data,
        type = type_swimmer(bar_fill = "Response", ongoing = "Ongoing", event_times = events))

# 5. Forest Plot with Alternating Stripes & Pooled Diamonds (Archetype 9)
# Subtle row striping eliminates eye drift across wide canvases
cliplot(HR ~ Variable, data = meta_df,
        type = type_forest(stripe = TRUE, diamond = TRUE, show_values = TRUE))
```

### Multi-Omics — Differential Expression in 3 Lines

``` r

# Volcano plot (y ~ x: significance ~ fold-change)
cliplot(-log10(padj) ~ logFC, data = deg_results,
        type = type_volcano(label_genes = "significant"))

# MA plot with LOESS smoothing
cliplot(logFC ~ baseMean, data = deg_results, type = "ma")

# Correlation heatmap
cliplot(expression_matrix, type = type_correlation(method = "spearman"))
```

|  |  |  |
|:--:|:--:|:--:|
| **Volcano** | **MA Plot** | **Correlation** |
| [![volcano](reference/figures/volcano.png)](https://vanhungtran.github.io/cliomicplot/man/figures/volcano.png) | [![MA](reference/figures/ma.png)](https://vanhungtran.github.io/cliomicplot/man/figures/ma.png) | [![Correlation](reference/figures/correlation.png)](https://vanhungtran.github.io/cliomicplot/man/figures/correlation.png) |
| **Heatmap** | **PCA** |  |
| [![heatmap](reference/figures/heatmap.png)](https://vanhungtran.github.io/cliomicplot/man/figures/heatmap.png) | [![PCA](reference/figures/pca.png)](https://vanhungtran.github.io/cliomicplot/man/figures/pca.png) |  |

### Nature / Cell / Science (cnsplots-Inspired)

New plot types inspired by the
[cnsplots](https://github.com/faridrashidi/cnsplots) gallery, rendered
in Nature/Science style (no in-figure titles, 300 dpi) — see
[`vignette("journal-plots")`](https://vanhungtran.github.io/cliomicplot/articles/journal-plots.md)
for the full real-data workflow.

|  |  |  |
|:--:|:--:|:--:|
| **ROC Curves** | **GSEA Dot Plot** | **UpSet** |
| [![ROC](reference/figures/roc.png)](https://vanhungtran.github.io/cliomicplot/man/figures/roc.png) | [![GSEA](reference/figures/gsea.png)](https://vanhungtran.github.io/cliomicplot/man/figures/gsea.png) | [![UpSet](reference/figures/upset.png)](https://vanhungtran.github.io/cliomicplot/man/figures/upset.png) |
| **Venn** | **Slope** | **Confusion Matrix** |
| [![Venn](reference/figures/venn.png)](https://vanhungtran.github.io/cliomicplot/man/figures/venn.png) | [![Slope](reference/figures/slope.png)](https://vanhungtran.github.io/cliomicplot/man/figures/slope.png) | [![Confusion](reference/figures/confusion.png)](https://vanhungtran.github.io/cliomicplot/man/figures/confusion.png) |
| **Donut** |  |  |
| [![Donut](reference/figures/donut.png)](https://vanhungtran.github.io/cliomicplot/man/figures/donut.png) |  |  |

### Recreating a Published Paper (Soares et al. 2025, *Biology of Sex Differences*)

The main figures of a real publication - “X-linked transcriptome
dysregulation across immune cells in systemic lupus erythematosus” (DOI:
`10.1186/s13293-025-00750-3`) - were recreated from the paper’s own
supplementary tables (bundled in `inst/extdata/sle_paper/`), rendered at
300 dpi in Nature style. See
[`vignette("recreate-paper")`](https://vanhungtran.github.io/cliomicplot/articles/recreate-paper.md)
and `inst/extdata/build_sle_figures.R`.

|  |  |  |
|:--:|:--:|:--:|
| **Fig. 1: X-linked dysregulation** | **Fig. 2: DIABLO classification** | **Fig. 3: XIST dysregulation** |
| [![SLE Fig 1](reference/figures/sle_fig1.png)](https://vanhungtran.github.io/cliomicplot/man/figures/sle_fig1.png) | [![SLE Fig 2](reference/figures/sle_fig2.png)](https://vanhungtran.github.io/cliomicplot/man/figures/sle_fig2.png) | [![SLE Fig 3](reference/figures/sle_fig3.png)](https://vanhungtran.github.io/cliomicplot/man/figures/sle_fig3.png) |
| **Fig. 4: XIST interactome** |  |  |
| [![SLE Fig 4](reference/figures/sle_fig4.png)](https://vanhungtran.github.io/cliomicplot/man/figures/sle_fig4.png) |  |  |

Plot types used: `type_boxplot`, `type_volcano`, `type_heatmap`,
`type_barplot` + `patchwork` composites.

### Microbial Ecology & Systems Biology (Inspired by ggClusterNet 2)

New ecological co-occurrence network architectures, keystone topological
role classification, and cross-domain multi-omics archetypes (Tao Wen et
al., *iMeta* 2025; Guimerà & Amaral, *Nature* 2005):

|  |  |  |
|:--:|:--:|:--:|
| **Zi-Pi Keystone Hub Plot** | **Triangular Heatmap + Mantel Links** | **Modular Polygon Ring (PolygonRr)** |
| [![ZiPi](reference/figures/zipi.png)](https://vanhungtran.github.io/cliomicplot/man/figures/zipi.png) | [![Mantel](reference/figures/mantel_triangle.png)](https://vanhungtran.github.io/cliomicplot/man/figures/mantel_triangle.png) | [![Polygon](reference/figures/polygon_network.png)](https://vanhungtran.github.io/cliomicplot/man/figures/polygon_network.png) |
| **Transkingdom Bipartite** | **Edge-Sign Dynamics** |  |
| [![Bipartite](reference/figures/bipartite.png)](https://vanhungtran.github.io/cliomicplot/man/figures/bipartite.png) | [![EdgeDynamics](reference/figures/edge_dynamics.png)](https://vanhungtran.github.io/cliomicplot/man/figures/edge_dynamics.png) |  |

### Distributions & Statistics

|  |  |  |
|:--:|:--:|:--:|
| **Boxplot** | **Violin** | **Ridge** |
| [![boxplot](reference/figures/boxplot.png)](https://vanhungtran.github.io/cliomicplot/man/figures/boxplot.png) | [![violin](reference/figures/violin.png)](https://vanhungtran.github.io/cliomicplot/man/figures/violin.png) | [![Ridge](reference/figures/ridge.png)](https://vanhungtran.github.io/cliomicplot/man/figures/ridge.png) |
| **Density** | **Histogram** | **Q-Q Plot** |
| [![Density](reference/figures/density.png)](https://vanhungtran.github.io/cliomicplot/man/figures/density.png) | [![Histogram](reference/figures/histogram.png)](https://vanhungtran.github.io/cliomicplot/man/figures/histogram.png) | [![QQ](reference/figures/qq.png)](https://vanhungtran.github.io/cliomicplot/man/figures/qq.png) |
| **Beeswarm** | **Raincloud** | **Jitter** |
| [![Beeswarm](reference/figures/beeswarm.png)](https://vanhungtran.github.io/cliomicplot/man/figures/beeswarm.png) | [![Raincloud](reference/figures/raincloud.png)](https://vanhungtran.github.io/cliomicplot/man/figures/raincloud.png) | [![Jitter](reference/figures/jitter.png)](https://vanhungtran.github.io/cliomicplot/man/figures/jitter.png) |

### Trend & Comparison

|  |  |  |
|:--:|:--:|:--:|
| **Scatter** | **Lines** | **LM / LOESS** |
| [![scatter](reference/figures/scatter.png)](https://vanhungtran.github.io/cliomicplot/man/figures/scatter.png) | [![Lines](reference/figures/lines.png)](https://vanhungtran.github.io/cliomicplot/man/figures/lines.png) | [![LM](reference/figures/lm.png)](https://vanhungtran.github.io/cliomicplot/man/figures/lm.png) |
| **Bubble** | **Dumbbell** | **Lollipop** |
| [![Bubble](reference/figures/bubble.png)](https://vanhungtran.github.io/cliomicplot/man/figures/bubble.png) | [![Dumbbell](reference/figures/dumbbell.png)](https://vanhungtran.github.io/cliomicplot/man/figures/dumbbell.png) | [![Lollipop](reference/figures/lollipop.png)](https://vanhungtran.github.io/cliomicplot/man/figures/lollipop.png) |

### Infographic & Pipeline

|  |  |  |
|:--:|:--:|:--:|
| **Clinical Trials Pipeline** | **Infographic Bar** | **Diamond Bubble Heatmap** |
| [![Trials](reference/figures/trials.png)](https://vanhungtran.github.io/cliomicplot/man/figures/trials.png) | [![Infobar](reference/figures/infobar.png)](https://vanhungtran.github.io/cliomicplot/man/figures/infobar.png) | [![BubbleHeatmap](reference/figures/bubble_heatmap.png)](https://vanhungtran.github.io/cliomicplot/man/figures/bubble_heatmap.png) |

### R Graph Gallery Favorites

|  |  |  |
|:--:|:--:|:--:|
| **Chord** | **Treemap** | **Dendrogram** |
| [![Chord](reference/figures/chord.png)](https://vanhungtran.github.io/cliomicplot/man/figures/chord.png) | [![Treemap](reference/figures/treemap.png)](https://vanhungtran.github.io/cliomicplot/man/figures/treemap.png) | [![Dendrogram](reference/figures/dendrogram.png)](https://vanhungtran.github.io/cliomicplot/man/figures/dendrogram.png) |
| **Circular Bar** | **Connected Scatter** | **2D Density** |
| [![Circbar](reference/figures/circular_bar.png)](https://vanhungtran.github.io/cliomicplot/man/figures/circular_bar.png) | [![Connected](reference/figures/connected.png)](https://vanhungtran.github.io/cliomicplot/man/figures/connected.png) | [![2D Density](reference/figures/density2d.png)](https://vanhungtran.github.io/cliomicplot/man/figures/density2d.png) |
| **Parallel Coords** | **Spineplot** | **Waffle** |
| [![Parallel](reference/figures/parallel.png)](https://vanhungtran.github.io/cliomicplot/man/figures/parallel.png) | [![Spineplot](reference/figures/spineplot.png)](https://vanhungtran.github.io/cliomicplot/man/figures/spineplot.png) | [![Waffle](reference/figures/waffle.png)](https://vanhungtran.github.io/cliomicplot/man/figures/waffle.png) |

Full list: `points`, `jitter`, `barplot`, `lines`, `histogram`,
`density`, `errorbar`, `ribbon`, `boxplot`, `violin`, `ridge`,
`volcano`, `forest`, `km`, `waterfall`, `swimmer`, `heatmap`, `pca`,
`ma`, `correlation`, `text`, `bubble`, `bubble_heatmap`, `lm`, `loess`,
`spineplot`, `rug`, `abline`, `qq`, `raincloud`, `dumbbell`, `lollipop`,
`beeswarm`, `radar`, `alluvial`, `waffle`, `chord`, `treemap`,
`streamgraph`, `connected`, `circular_bar`, `density2d`, `parallel`,
`dendrogram`, `trials`, `infobar`, `rankabundance`, `pattern`,
`deg_compare`, `roc`, `gsea`, `upset`, `venn`, `slope`, `confusion`,
`donut`, `manhattan`, `bubble_matrix`, `sharing_heatmap`,
`module_compare`, `cross_network`, `module_trait`, `module_env`, `zipi`,
`mantel_triangle`, `polygon_network`, `bipartite`, `edge_dynamics`.

------------------------------------------------------------------------

## Themes — Publication Ready

11 built-in themes. One function call.

``` r

clitheme("nature")     # persistent theme for all subsequent plots
cliplot(mpg ~ wt, data = mtcars)
clitheme()             # reset to default
```

Or per-plot:

``` r

cliplot(mpg ~ wt, data = mtcars, theme = "dark")
```

| Theme | Style | Journal / Use |
|----|----|----|
| `cli_bw` | Clean black-and-white | Default |
| `cli_classic` | Classic with axis lines | Base R aesthetic |
| `cli_minimal` | Minimalist | Modern general use |
| `nature` | Nature Publishing Group | Nature journals |
| `science` | Science / AAAS | *Science* |
| `nejm` | NEJM | *New England Journal of Medicine* |
| `lancet` | The Lancet | *The Lancet* |
| `cell` | Cell Press | *Cell* and family |
| `broadsheet` | Print-optimized with subtle grid | General publication |
| `showcase` | Polished presentation | Slides, posters |
| `dark` | Dark background | Talks, dashboards |

Register custom themes with
`clitheme_register("mytheme", base = "cli_bw", ...)`.

------------------------------------------------------------------------

## Color Palettes

55+ built-in palettes. Discrete, sequential, diverging, and
journal-specific.

``` r

cli_palette_list()               # see all names
cli_palette_show("cosmic")       # preview a palette

# In plots
cliplot(mpg ~ wt | cyl, data = mtcars, palette = "npg")

# Standalone ggplot2 scales
ggplot(iris, aes(Sepal.Length, Petal.Length, color = Species)) +
  geom_point(size = 3) +
  palette_scale("jama", "color")
```

| Category | Palettes |
|----|----|
| Journals | `jco`, `nejm`, `lancet`, `npg`, `jama`, `bmj`, `frontiers` |
| Genomics | `ucscgb`, `igv`, `locuszoom`, `cosmic`, `cosmic_sig`, `gsea`, `volcano` |
| Accessibility | `okabe_ito`, `tableau10`, `tol_muted` |
| D3 / Web | `d3_category10`, `d3_category20`, `flatui`, `material`, `bs5` |
| Sequential | `blues`, `reds`, `greens`, `purples`, `oranges` |
| Diverging | `heatmap_rdbu`, `heatmap_rdylbu`, `heatmap_prgn`, `rd_yl_gn`, `spectral`, `pi_yg` |
| Dark | `neon`, `cyberpunk` |
| Soft | `pastel`, `soft` |
| Sci-fi | `futurama`, `rickandmorty`, `simpsons`, `startrek` |

------------------------------------------------------------------------

## Markdown Text

Rich text in titles and labels with
[`cli_markdown()`](https://vanhungtran.github.io/cliomicplot/reference/cli_markdown.md):

``` r

cliplot(len ~ dose, data = ToothGrowth, type = "boxplot",
        title = "**Tooth Length** by Vitamin C Dose",
        subtitle = "*p* &lt; 0.05 for all pairwise comparisons",
        ylab = "Length (mm)") +
  cli_markdown()
```

------------------------------------------------------------------------

## For Standalone ggplot2 Use

Use
[`palette_scale()`](https://vanhungtran.github.io/cliomicplot/reference/palette_scale.md)
to drop cliomicplot palettes into any ggplot:

``` r

library(ggplot2)
ggplot(iris, aes(Sepal.Length, Petal.Length, color = Species)) +
  geom_point() +
  palette_scale("cosmic", "color")

# Continuous palettes too
ggplot(faithfuld, aes(waiting, eruptions, fill = density)) +
  geom_tile() +
  palette_scale("heatmap_rdbu", "fill", type = "continuous")
```

------------------------------------------------------------------------

## Vignettes

Organized into 5 logical parts matching the online handbook [Clinical
and Omics Data Visualization in
R](https://vanhungtran.github.io/cliomicplot_book/):

- **Part I: Graphic Grammar & Design System**:
  - [`vignette("cliomicplot")`](https://vanhungtran.github.io/cliomicplot/articles/cliomicplot.md)
    — Core grammar, constructor functions, and layer composition
  - [`vignette("themes-palettes")`](https://vanhungtran.github.io/cliomicplot/articles/themes-palettes.md)
    — 13 journal themes and CVD-safe color palettes
  - [`vignette("journal-plots")`](https://vanhungtran.github.io/cliomicplot/articles/journal-plots.md)
    — Journal trim sizing (`cli_journal_size`) and
    [`cli_scifig_qa()`](https://vanhungtran.github.io/cliomicplot/reference/cli_scifig_qa.md)
    compliance gate
  - [`vignette("distributions-statistics")`](https://vanhungtran.github.io/cliomicplot/articles/distributions-statistics.md)
    — 14 distribution and statistical plot types (boxplots, violin
    anatomies, split/CLD violins, rainclouds, ridgelines, densities,
    histograms, Q-Q, beeswarm, jitter, 2D contours)
- **Part II: Clinical Trials & Survival Analysis**:
  - [`vignette("oncology")`](https://vanhungtran.github.io/cliomicplot/articles/oncology.md)
    — Kaplan-Meier milestones, Cox forest plots, RECIST waterfall,
    swimmer timelines, and MCID
- **Part III: High-Dimensional Omics Visualizations**:
  - [`vignette("volcano-plot")`](https://vanhungtran.github.io/cliomicplot/articles/volcano-plot.md)
    — Differential expression volcano plots with NCBI GEO GSE121212
  - [`vignette("multiomics")`](https://vanhungtran.github.io/cliomicplot/articles/multiomics.md)
    — Translational proteomics, GSEA cascades, and diamond bubble
    heatmaps
  - [`vignette("microbiome-mgwas")`](https://vanhungtran.github.io/cliomicplot/articles/microbiome-mgwas.md)
    — Cutaneous metagenomics, host *FLG* genetics, mGWAS, and dyad
    strain sharing
- **Part IV: Systems Biology & Coupled Multi-Network Architectures**:
  - [`vignette("coupled-networks")`](https://vanhungtran.github.io/cliomicplot/articles/coupled-networks.md)
    — Cross-condition networks, 4 topological styles, 4-corner
    environmental heatmaps, and preservation testing
- **Part V: Publication Composites & Applied Case Studies**:
  - [`vignette("case-study-atopic-dermatitis")`](https://vanhungtran.github.io/cliomicplot/articles/case-study-atopic-dermatitis.md)
    — Translational multi-omics case study in atopic dermatitis
  - [`vignette("case-study-cancer-immunotherapy")`](https://vanhungtran.github.io/cliomicplot/articles/case-study-cancer-immunotherapy.md)
    — Immuno-oncology clinical trial endpoint reporting
  - [`vignette("recreate-paper")`](https://vanhungtran.github.io/cliomicplot/articles/recreate-paper.md)
    — Published paper reproduction: SLE X-chromosome dysregulation
    (Soares et al., *Biol Sex Differ* 2025)
  - [`vignette("recreate-nature-communications-polyps")`](https://vanhungtran.github.io/cliomicplot/articles/recreate-nature-communications-polyps.md)
    — Published paper reproduction: Granzyme K+ CD8+ T cells in nasal
    polyps and cross-tissue chronic inflammation (Sun et al., *Nat
    Commun* 2024)
  - [`vignette("reproduce-nature-metabolism-microplastics")`](https://vanhungtran.github.io/cliomicplot/articles/reproduce-nature-metabolism-microplastics.md)
    — Published paper reproduction & audit: Nanoplastics-induced liver
    lipidomics, snRNA-seq, proteomics, and histology (*Nat Metab* 2026)
  - [`vignette("microbiome-alpha-diversity")`](https://vanhungtran.github.io/cliomicplot/articles/microbiome-alpha-diversity.md)
    — Microbiome alpha diversity meta-analysis: 7-figure publication
    suite across 5,217 samples (`type_pca_biplot`, `type_cld_violin`,
    vertical Spearman `type_dendrogram`)

------------------------------------------------------------------------

## References

- **tinyplot** — formula-interface inspiration
  ([github.com/grantmcdermott/tinyplot](https://github.com/grantmcdermott/tinyplot))
- **ggsci** — journal palette inspiration
  ([nanx.me/ggsci](https://nanx.me/ggsci/))
- **survminer** — survival plotting engine
- **ComplexHeatmap** — heatmap engine for omics data

------------------------------------------------------------------------

## License

MIT © 2026 Van Hung Huynh-Tran
