# cliomicplot <img src="man/figures/logo.png" align="right" height="140" alt="cliomicplot logo"/>

<h1 align="left">
  <b>cliomicplot</b><br/>
  <sub><i>Publication-Ready Clinical &amp; Multi-Omics Visualizations</i></sub>
</h1>

<!-- badges: start -->
<p>
  <a href="https://www.r-project.org/"><img src="https://img.shields.io/badge/R-%E2%89%A5%204.0.0-276DC3?logo=r&logoColor=white" alt="R version"/></a>
  <a href="LICENSE"><img src="https://img.shields.io/badge/License-MIT-yellow.svg" alt="License: MIT"/></a>
  <a href="https://ggplot2.tidyverse.org/"><img src="https://img.shields.io/badge/Built%20on-ggplot2-2171B5?logo=r" alt="Built on ggplot2"/></a>
  <a href="#"><img src="https://img.shields.io/badge/Plot%20Types-70+-20854E" alt="Plot Types"/></a>
  <a href="#"><img src="https://img.shields.io/badge/Palettes-55+-E18727" alt="Palettes"/></a>
  <a href="#"><img src="https://img.shields.io/badge/Themes-15-7E6148" alt="Themes"/></a>
  <img src="https://img.shields.io/badge/Version-0.1.9-3C5488" alt="Version 0.1.9"/>
  <a href="https://vanhungtran.github.io/cliomicplot_book/"><img src="https://img.shields.io/badge/Handbook-Online_Book-002060.svg" alt="Online Handbook"/></a>
</p>
<!-- badges: end -->

One-line formula grammar (`y ~ x | group`) for publication-grade clinical trial, single-cell, microbiome, proteomics, and systems biology figures in R. Built on `ggplot2` with Nature, Science, Cell, NEJM, and Lancet presets, built-in hypothesis testing, and automated SciFig QA checks.

Read the full 27-chapter online handbook: **[Clinical and Omics Data Visualization in R with cliomicplot](https://vanhungtran.github.io/cliomicplot_book/)**

---

## Publication Figure Showcase

Click any figure to open the high-resolution interactive zoom lightbox. Every plot below is reproduced directly from R code in the package vignettes and online handbook.

<div class="cli-hero-card">
<div class="cli-hero-header">
<p class="cli-hero-title">Microbiome Alpha Diversity Meta-Analysis (5,217 Gut Samples, 15 Cohorts)</p>
<span class="cli-hero-badge">Microbiome &amp; Biostatistics</span>
</div>
<img src="man/figures/hero_alpha_synthesis.png" alt="Microbiome Alpha Diversity Meta-Analysis Synthesis Panel"/>
<p class="cli-hero-caption">2×2 publication composite combining <code>type_pca_biplot()</code> (18 diversity indices collapsing to 83.1% variance), ASV–singleton OLS invariance, <code>type_cld_violin()</code> (Kruskal-Wallis + Dunn BH-FDR CLD pill badges across 16S primer regions), and a 68-study literature survey. <a href="articles/microbiome-alpha-diversity.html">View full vignette →</a></p>
</div>

<div class="cli-hero-grid">
<div class="cli-hero-card">
<div class="cli-hero-header">
<p class="cli-hero-title">Multi-Arm Trial Trajectory with 95% CIs</p>
<span class="cli-hero-badge">Clinical Trials</span>
</div>
<img src="man/figures/hero_clinical_trajectory.png" alt="Multi-Arm Clinical Trial Trajectory with 95% CIs and Pairwise Testing"/>
<p class="cli-hero-caption"><code>type_trajectory(stat.test = "t.test", stat.ci = TRUE, errorbar = "ci", show_ci = TRUE)</code> overlays patient spaghetti paths, 95% CI ribbons, Student's <em>t</em> crossbars, and visit-wise <em>P</em>-values with difference CIs. <a href="articles/oncology.html">Oncology vignette →</a></p>
</div>
<div class="cli-hero-card">
<div class="cli-hero-header">
<p class="cli-hero-title">RECIST 1.1 Waterfall &amp; Swimmer Composite</p>
<span class="cli-hero-badge">Oncology</span>
</div>
<img src="man/figures/hero_oncology_recist.png" alt="Phase II Oncology RECIST Waterfall and Swimmer Composite"/>
<p class="cli-hero-caption">Best target-lesion percentage change (<code>type_waterfall()</code> with PR −30% / PD +20% thresholds) paired with patient-level response timelines and ongoing therapy indicators (<code>type_swimmer()</code>). <a href="articles/oncology.html">Oncology vignette →</a></p>
</div>
</div>

<div class="cli-hero-card">
<div class="cli-hero-header">
<p class="cli-hero-title">Multi-Contrast Transcriptomics Differential Expression (NCBI GEO GSE121212)</p>
<span class="cli-hero-badge">Bulk RNA-seq</span>
</div>
<img src="man/figures/hero_volcano_composite.png" alt="4-Panel Transcriptomics Volcano Composite"/>
<p class="cli-hero-caption">Four-contrast Nature-style composite generated with <code>type_volcano()</code> comparing atopic dermatitis vs healthy skin, psoriasis vs healthy skin, head-to-head AD vs psoriasis, and longitudinal treatment normalization. <a href="articles/volcano-plot.html">Volcano vignette →</a></p>
</div>

<div class="cli-hero-grid">
<div class="cli-hero-card">
<div class="cli-hero-header">
<p class="cli-hero-title">Coupled 4-Corner Environmental Network</p>
<span class="cli-hero-badge">Systems Biology</span>
</div>
<img src="man/figures/hero_env_network.png" alt="Coupled 4-Corner Environmental and Microbiome Network"/>
<p class="cli-hero-caption">Central modular microbiome co-occurrence network linked via Mantel and Spearman edges to four peripheral triangular correlation matrices (<code>cliplot_env_network()</code>). <a href="articles/coupled-networks.html">Coupled networks vignette →</a></p>
</div>
<div class="cli-hero-card">
<div class="cli-hero-header">
<p class="cli-hero-title">Clustered 18×18 Spearman Correlation Matrix</p>
<span class="cli-hero-badge">Multi-Metric Omics</span>
</div>
<img src="man/figures/hero_alpha_corr.png" alt="Clustered 18x18 Spearman Correlation Matrix"/>
<p class="cli-hero-caption">Ward.D2 hierarchically clustered correlation matrix (<code>type_correlation(cluster = TRUE, cluster_abs = TRUE)</code>) with automatic white/charcoal numeric text contrast. <a href="articles/microbiome-alpha-diversity.html">Alpha diversity vignette →</a></p>
</div>
</div>

<div class="cli-hero-card">
<div class="cli-hero-header">
<p class="cli-hero-title">Single-Nucleus RNA-seq Atlas (35,151 Liver Nuclei, 9 Cell Types)</p>
<span class="cli-hero-badge">Single-Cell Atlas</span>
</div>
<img src="man/figures/hero_snrna_atlas.png" alt="Single-Nucleus RNA-seq Multi-Panel Atlas"/>
<p class="cli-hero-caption">Six-panel reproduction figure from GSE291616 pairing UMAP embeddings, canonical marker dot plots, treatment-group stratification, sample composition bars, barcode-rank curves, and QC filtration cascades. <a href="articles/reproduce-nature-metabolism-microplastics.html">Multi-omics reproduction vignette →</a></p>
</div>

<div class="cli-hero-card">
<div class="cli-hero-header">
<p class="cli-hero-title">Targeted Liver Lipidomics 5-Panel Remodeling &amp; Audit</p>
<span class="cli-hero-badge">Lipidomics &amp; Reproducibility</span>
</div>
<img src="man/figures/hero_lipidomics.png" alt="Targeted Liver Lipidomics 5-Panel Composite"/>
<p class="cli-hero-caption">Five-panel composite integrating 19 lipid class log2 fold-changes, double-bond index (DBI) shifts, individual liver boxplots, species-level profiles, and a published-claim reproducibility audit (ST003776). <a href="articles/reproduce-nature-metabolism-microplastics.html">Multi-omics reproduction vignette →</a></p>
</div>

---

## Quick Start

```r
# install.packages("remotes")
# remotes::install_github("vanhungtran/cliomicplot")
library(cliomicplot)

# One line = a publication-ready figure
cliplot(Surv(time, status) ~ sex, data = lung,
        type = "km", theme = "nejm", palette = "jama",
        title = "**Overall Survival** by Sex") +
  cli_markdown()
```

That's it. No `ggplot()` boilerplate, no manual `theme()` tweaking, no `ggsave()` dance.

---

## Why cliomicplot?

**Raw ggplot2** for a grouped boxplot with stats:

```r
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

```r
cliplot(len ~ dose, data = ToothGrowth,
        type = "boxplot", palette = "jco",
        stat.test = "t.test", title = "Tooth Length by Dose")
```

> **~80% less code.** Formula interface, auto-legends, journal themes, and statistical annotations built in.

| What you get for free | Base ggplot2 | cliomicplot |
|---|---|---|
| Formula interface (`y ~ x \| group`) | — | ✅ |
| Auto-legend + auto-facet | Manual | ✅ |
| Statistical annotations | Needs `ggpubr` | ✅ Built-in |
| Journal themes (Nature, NEJM, etc.) | Manual tweaking | ✅ `theme = "nejm"` |
| 55+ colorblind-safe palettes | Manual selection | ✅ `palette = "jco"` |
| Markdown in titles/labels | Needs `ggtext` | ✅ `cli_markdown()` |
| Save to file | Separate `ggsave()` | ✅ `file = "plot.pdf"` |
| Persistent global theme | `theme_set()` | ✅ `clitheme("nature")` |

---

## Installation

```r
# From GitHub
remotes::install_github("vanhungtran/cliomicplot")

# Dependencies (installed automatically, but pre-install if needed)
install.packages(c("ggplot2", "scales", "survival", "reshape2", "ggrepel", "ggtext"))

# Optional: richer heatmaps (ComplexHeatmap) and extended survival plotting (survminer)
install.packages(c("ComplexHeatmap", "survminer", "ggpubr", "patchwork"))
```

---

## The Formula API

cliomicplot uses `y ~ x | group` — the same convention you already know.

| Formula | What it does |
|---|---|
| `y ~ x` | y vs. x (scatter/line) |
| `y ~ x \| group` | Grouped, auto-legend, auto-palette |
| `~ x \| group` | One-sided distributional plot |
| `Surv(time, status) ~ group` | Kaplan-Meier survival |
| `status ~ time \| group` | Competing-risks Aalen-Johansen CIF & Gray's test |
| `size ~ time \| clone` | Nested Muller/fishplot clonal evolution (`type = "fishplot"`) |
| `HR ~ Variable \| Subgroup` | Forest plot |

**All arguments in one call:**

| Argument | Purpose | Example |
|---|---|---|
| `type` | Plot type | `"boxplot"`, `type_km(risk_table = TRUE)` |
| `palette` | Color palette | `"jco"`, `"nejm"`, `"cosmic"` |
| `theme` | Theme | `"nature"`, `"dark"`, `"broadsheet"` |
| `facet` | Faceting formula | `facet = ~ dose` |
| `stat.test` | Statistical test | `"wilcox.test"`, `"anova"` |
| `file` | Save to file | `"figure1.pdf"` |
| `width`, `height` | Output dimensions | `width = 8`, `height = 6` |

### Global Defaults: `clipar()`

Set defaults for all plots — like `par()` for base R:

```r
clipar(palette.qualitative = "nejm", stat.test = "wilcox.test",
       file.width = 8, file.height = 6, file.res = 600)

clipar("palette.qualitative")  # query a single parameter
# [1] "nejm"
```

---

## Gallery

Every figure is a single `cliplot()` call. Click any image to enlarge.

### Clinical Oncology — 7 Lines of Code

```r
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

| | | | |
|:---:|:---:|:---:|:---:|
| **Kaplan-Meier** | **Forest Plot** | **Waterfall** | **Swimmer** |
| [![KM](man/figures/km.png)](man/figures/km.png) | [![Forest](man/figures/forest.png)](man/figures/forest.png) | [![Waterfall](man/figures/waterfall.png)](man/figures/waterfall.png) | [![Swimmer](man/figures/swimmer.png)](man/figures/swimmer.png) |

<div class="cli-hero-card">
<div class="cli-hero-header">
<p class="cli-hero-title">Competing Risks Cumulative Incidence (Aalen-Johansen CIF &amp; Gray's Test)</p>
<span class="cli-hero-badge">Survival &amp; Competing Risks</span>
</div>
<img src="man/figures/competing_risks.png" alt="Competing Risks Cumulative Incidence with Gray's Test and Risk Table"/>
<p class="cli-hero-caption"><code>cliplot(status ~ time | arm, data = generate_demo_competing_risks(), type = type_competing_risks(milestones = c(12, 24)))</code> estimates cause-specific Aalen-Johansen CIFs with 95% confidence ribbons, Gray's test <em>p</em>-values, landmark milestones, and an aligned numbers-at-risk table. <a href="https://vanhungtran.github.io/cliomicplot_book/03-survival-analysis.html">Survival chapter →</a></p>
</div>

<div class="cli-hero-card">
<div class="cli-hero-header">
<p class="cli-hero-title">Tumor Clonal Evolution, Phylogenetic Trees &amp; VAF Spectra</p>
<span class="cli-hero-badge">Cancer Genomics</span>
</div>
<img src="man/figures/clonal_evolution.png" alt="5-Panel Tumor Clonal Evolution Composite"/>
<p class="cli-hero-caption">Five-panel Nature-style composite pairing nested Muller/fishplot trajectories (<code>type_fishplot()</code>), high-plasticity gene expression heatmap, clonal phylogenetic trees (<code>type_phylo_tree()</code>), and VAF histograms from <code>generate_demo_clonal_evolution()</code>. <a href="https://vanhungtran.github.io/cliomicplot_book/09-genomics-and-mgwas.html">Genomics chapter →</a></p>
</div>

### Clinical Trials & Cohort Studies (Journal Archetypes)

New clinical visualization archetypes adhering to Nature, Cell, and Science reporting standards and real-world clinical cohort figures:

```r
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

```r
# Volcano plot (y ~ x: significance ~ fold-change)
cliplot(-log10(padj) ~ logFC, data = deg_results,
        type = type_volcano(label_genes = "significant"))

# MA plot with LOESS smoothing
cliplot(logFC ~ baseMean, data = deg_results, type = "ma")

# Correlation heatmap
cliplot(expression_matrix, type = type_correlation(method = "spearman"))
```

| | | |
|:---:|:---:|:---:|
| **Volcano** | **MA Plot** | **Correlation** |
| [![volcano](man/figures/volcano.png)](man/figures/volcano.png) | [![MA](man/figures/ma.png)](man/figures/ma.png) | [![Correlation](man/figures/correlation.png)](man/figures/correlation.png) |
| **Heatmap** | **PCA** | |
| [![heatmap](man/figures/heatmap.png)](man/figures/heatmap.png) | [![PCA](man/figures/pca.png)](man/figures/pca.png) | |

### Nature / Cell / Science (cnsplots-Inspired)

New plot types inspired by the [cnsplots](https://github.com/faridrashidi/cnsplots) gallery, rendered in Nature/Science style (no in-figure titles, 300 dpi) — see `vignette("journal-plots")` for the full real-data workflow.

| | | |
|:---:|:---:|:---:|
| **ROC Curves** | **GSEA Dot Plot** | **UpSet** |
| [![ROC](man/figures/roc.png)](man/figures/roc.png) | [![GSEA](man/figures/gsea.png)](man/figures/gsea.png) | [![UpSet](man/figures/upset.png)](man/figures/upset.png) |
| **Venn** | **Slope** | **Confusion Matrix** |
| [![Venn](man/figures/venn.png)](man/figures/venn.png) | [![Slope](man/figures/slope.png)](man/figures/slope.png) | [![Confusion](man/figures/confusion.png)](man/figures/confusion.png) |
| **Donut** | | |
| [![Donut](man/figures/donut.png)](man/figures/donut.png) | | |

### Recreating a Published Paper (Soares et al. 2025, *Biology of Sex Differences*)

The main figures of a real publication - "X-linked transcriptome dysregulation across immune cells in systemic lupus erythematosus" (DOI: `10.1186/s13293-025-00750-3`) - were recreated from the paper's own supplementary tables (bundled in `inst/extdata/sle_paper/`), rendered at 300 dpi in Nature style. See `vignette("recreate-paper")` and `inst/extdata/build_sle_figures.R`.

| | | |
|:---:|:---:|:---:|
| **Fig. 1: X-linked dysregulation** | **Fig. 2: DIABLO classification** | **Fig. 3: XIST dysregulation** |
| [![SLE Fig 1](man/figures/sle_fig1.png)](man/figures/sle_fig1.png) | [![SLE Fig 2](man/figures/sle_fig2.png)](man/figures/sle_fig2.png) | [![SLE Fig 3](man/figures/sle_fig3.png)](man/figures/sle_fig3.png) |
| **Fig. 4: XIST interactome** | | |
| [![SLE Fig 4](man/figures/sle_fig4.png)](man/figures/sle_fig4.png) | | |

Plot types used: `type_boxplot`, `type_volcano`, `type_heatmap`, `type_barplot` + `patchwork` composites.

### Microbial Ecology & Systems Biology (Inspired by ggClusterNet 2)

New ecological co-occurrence network architectures, keystone topological role classification, and cross-domain multi-omics archetypes (Tao Wen et al., *iMeta* 2025; Guimerà & Amaral, *Nature* 2005):

| | | |
|:---:|:---:|:---:|
| **Zi-Pi Keystone Hub Plot** | **Triangular Heatmap + Mantel Links** | **Modular Polygon Ring (PolygonRr)** |
| [![ZiPi](man/figures/zipi.png)](man/figures/zipi.png) | [![Mantel](man/figures/mantel_triangle.png)](man/figures/mantel_triangle.png) | [![Polygon](man/figures/polygon_network.png)](man/figures/polygon_network.png) |
| **Transkingdom Bipartite** | **Edge-Sign Dynamics** | |
| [![Bipartite](man/figures/bipartite.png)](man/figures/bipartite.png) | [![EdgeDynamics](man/figures/edge_dynamics.png)](man/figures/edge_dynamics.png) | |

### Distributions & Statistics

| | | |
|:---:|:---:|:---:|
| **Violin** | **Ridge** | **Beeswarm** |
| [![violin](man/figures/violin.png)](man/figures/violin.png) | [![Ridge](man/figures/ridge.png)](man/figures/ridge.png) | [![Beeswarm](man/figures/beeswarm.png)](man/figures/beeswarm.png) |
| **Between-Group Stats (`betweenstats`)** | | |
| [![Betweenstats](man/figures/betweenstats_forms.png)](man/figures/betweenstats_forms.png) | | |

### Trend & Comparison

| | | |
|:---:|:---:|:---:|
| **Lines** | **Bubble** | **Dumbbell** |
| [![Lines](man/figures/lines.png)](man/figures/lines.png) | [![Bubble](man/figures/bubble.png)](man/figures/bubble.png) | [![Dumbbell](man/figures/dumbbell.png)](man/figures/dumbbell.png) |
| **Lollipop** | **Pie-Scatter** | **PCA + Pie Callouts** |
| [![Lollipop](man/figures/lollipop.png)](man/figures/lollipop.png) | [![Pie-Scatter](man/figures/pie_scatter.png)](man/figures/pie_scatter.png) | [![PCA Pie](man/figures/pca_pie.png)](man/figures/pca_pie.png) |

### Infographic & Pipeline

| | | |
|:---:|:---:|:---:|
| **Clinical Trials Pipeline** | **Infographic Bar** | **Diamond Bubble Heatmap** |
| [![Trials](man/figures/trials.png)](man/figures/trials.png) | [![Infobar](man/figures/infobar.png)](man/figures/infobar.png) | [![BubbleHeatmap](man/figures/bubble_heatmap.png)](man/figures/bubble_heatmap.png) |
| **Radial Bubble Tree** | **Intervention Heatmap** | **Longitudinal Event Matrix** |
| [![RadialBubble](man/figures/radial_bubble.png)](man/figures/radial_bubble.png) | [![InterventionHeatmap](man/figures/intervention_heatmap.png)](man/figures/intervention_heatmap.png) | [![EventMatrix](man/figures/event_matrix.png)](man/figures/event_matrix.png) |
| **Clade-Collapsed Tree** | **Edge-Bundling Network** | **Clinical Sankey Flow** |
| [![CladeTree](man/figures/clade_tree.png)](man/figures/clade_tree.png) | [![EdgeBundling](man/figures/edge_bundling.png)](man/figures/edge_bundling.png) | [![Sankey](man/figures/sankey.png)](man/figures/sankey.png) |

### Clinical Trial & Crossover Reporting

End-to-end clinical trial figures via `generate_demo_clinical_trial()` and six dedicated types: cumulative response (`ecdf`), individual patient trajectories (`spaghetti`), stacked sub-scores (`stacked_bar`), multi-endpoint bars (`grouped_bar`), adverse event SOC bubbles (`ae_bubble`), and safety laboratory reference-range trajectories (`lab_shift`):

| | |
|:---:|:---:|
| **Clinical Trial 6-Panel Suite** | **Biologics Contrast Palette (`"biologics"`)** |
| [![Clinical Trial Suite](man/figures/clinical_trial_suite.png)](man/figures/clinical_trial_suite.png) | [![Biologics Palette](man/figures/biologics_palette_showcase.png)](man/figures/biologics_palette_showcase.png) |

### Multi-Omics Prediction, Causal Mediation & Clonal Evolution

Integrated multi-omics biomarker discovery (`lefse`), causal mediation triangles (`mediation`), model calibration (`calibration`), decision curve analysis (`dca`), regression with bottom-anchored KDE (`obs_pred`, `importance`, `reg_kde`), and 5-mode tumor evolutionary fishplots (`fishplot` + `generate_demo_evolution_modes()`):

| | | |
|:---:|:---:|:---:|
| **Multi-Omics & ML Evaluation** | **Regression, Importance & KDE** | **Tumor Evolution Modes** |
| [![MultiOmics Suite](man/figures/multiomics_prediction_suite.png)](man/figures/multiomics_prediction_suite.png) | [![Reg KDE 4-Panel](man/figures/reg_kde_4panel.png)](man/figures/reg_kde_4panel.png) | [![Evolution Modes](man/figures/evolution_modes.png)](man/figures/evolution_modes.png) |

### R Graph Gallery Favorites

| | | |
|:---:|:---:|:---:|
| **Chord** | **Treemap** | **Dendrogram** |
| [![Chord](man/figures/chord.png)](man/figures/chord.png) | [![Treemap](man/figures/treemap.png)](man/figures/treemap.png) | [![Dendrogram](man/figures/dendrogram.png)](man/figures/dendrogram.png) |
| **Circular Bar** | **Connected Scatter** | **2D Density** |
| [![Circbar](man/figures/circular_bar.png)](man/figures/circular_bar.png) | [![Connected](man/figures/connected.png)](man/figures/connected.png) | [![2D Density](man/figures/density2d.png)](man/figures/density2d.png) |
| **Parallel Coords** | **Waffle** | |
| [![Parallel](man/figures/parallel.png)](man/figures/parallel.png) | [![Waffle](man/figures/waffle.png)](man/figures/waffle.png) | |

Full list: `points`, `jitter`, `barplot`, `lines`, `histogram`, `density`, `errorbar`, `ribbon`, `boxplot`, `violin`, `ridge`, `volcano`, `forest`, `km`, `competing_risks`, `waterfall`, `swimmer`, `heatmap`, `pca`, `ma`, `correlation`, `text`, `bubble`, `bubble_heatmap`, `lm`, `loess`, `spineplot`, `rug`, `abline`, `qq`, `raincloud`, `dumbbell`, `lollipop`, `beeswarm`, `radar`, `alluvial`, `waffle`, `chord`, `treemap`, `streamgraph`, `connected`, `circular_bar`, `density2d`, `parallel`, `dendrogram`, `trials`, `infobar`, `rankabundance`, `pattern`, `deg_compare`, `roc`, `obs_pred`, `importance`, `reg_kde`, `ecdf`, `spaghetti`, `ae_bubble`, `lab_shift`, `stacked_bar`, `grouped_bar`, `betweenstats`, `lefse`, `mediation`, `dca`, `calibration`, `fishplot`, `phylo_tree`, `gsea`, `upset`, `venn`, `slope`, `confusion`, `donut`, `manhattan`, `bubble_matrix`, `sharing_heatmap`, `module_compare`, `cross_network`, `module_trait`, `module_env`, `zipi`, `mantel_triangle`, `polygon_network`, `bipartite`, `edge_dynamics`, `pie_scatter`, `pca_pie`, `radial_bubble`, `intervention_heatmap`, `event_matrix`, `clade_tree`, `edge_bundling`, `sankey`.

---

## Themes — Publication Ready

11 built-in themes. One function call.

```r
clitheme("nature")     # persistent theme for all subsequent plots
cliplot(mpg ~ wt, data = mtcars)
clitheme()             # reset to default
```

Or per-plot:

```r
cliplot(mpg ~ wt, data = mtcars, theme = "dark")
```

| Theme | Style | Journal / Use |
|---|---|---|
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

Register custom themes with `clitheme_register("mytheme", base = "cli_bw", ...)`.

---

## Color Palettes

55+ built-in palettes. Discrete, sequential, diverging, and journal-specific.

```r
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
|---|---|
| Journals | `jco`, `nejm`, `lancet`, `npg`, `jama`, `bmj`, `frontiers` |
| Genomics | `ucscgb`, `igv`, `locuszoom`, `cosmic`, `cosmic_sig`, `gsea`, `volcano` |
| Accessibility | `okabe_ito`, `tableau10`, `tol_muted` |
| D3 / Web | `d3_category10`, `d3_category20`, `flatui`, `material`, `bs5` |
| Sequential | `blues`, `reds`, `greens`, `purples`, `oranges` |
| Diverging | `heatmap_rdbu`, `heatmap_rdylbu`, `heatmap_prgn`, `rd_yl_gn`, `spectral`, `pi_yg` |
| Dark | `neon`, `cyberpunk` |
| Soft | `pastel`, `soft` |
| Sci-fi | `futurama`, `rickandmorty`, `simpsons`, `startrek` |

---

## Markdown Text

Rich text in titles and labels with `cli_markdown()`:

```r
cliplot(len ~ dose, data = ToothGrowth, type = "boxplot",
        title = "**Tooth Length** by Vitamin C Dose",
        subtitle = "*p* &lt; 0.05 for all pairwise comparisons",
        ylab = "Length (mm)") +
  cli_markdown()
```

---

## For Standalone ggplot2 Use

Use `palette_scale()` to drop cliomicplot palettes into any ggplot:

```r
library(ggplot2)
ggplot(iris, aes(Sepal.Length, Petal.Length, color = Species)) +
  geom_point() +
  palette_scale("cosmic", "color")

# Continuous palettes too
ggplot(faithfuld, aes(waiting, eruptions, fill = density)) +
  geom_tile() +
  palette_scale("heatmap_rdbu", "fill", type = "continuous")
```

---

## Vignettes

Organized into 5 logical parts matching the online handbook [Clinical and Omics Data Visualization in R](https://vanhungtran.github.io/cliomicplot_book/):

- **Part I: Graphic Grammar & Design System**:
  - `vignette("cliomicplot")` — Core grammar, constructor functions, and layer composition
  - `vignette("themes-palettes")` — 13 journal themes and CVD-safe color palettes
  - `vignette("journal-plots")` — Journal trim sizing (`cli_journal_size`) and `cli_scifig_qa()` compliance gate
  - `vignette("distributions-statistics")` — 14 distribution and statistical plot types (boxplots, violin anatomies, split/CLD violins, rainclouds, ridgelines, densities, histograms, Q-Q, beeswarm, jitter, 2D contours)
- **Part II: Clinical Trials & Survival Analysis**:
  - `vignette("oncology")` — Kaplan-Meier milestones, Cox forest plots, RECIST waterfall, swimmer timelines, and MCID
- **Part III: High-Dimensional Omics Visualizations**:
  - `vignette("volcano-plot")` — Differential expression volcano plots with NCBI GEO GSE121212
  - `vignette("multiomics")` — Translational proteomics, GSEA cascades, and diamond bubble heatmaps
  - `vignette("microbiome-mgwas")` — Cutaneous metagenomics, host *FLG* genetics, mGWAS, and dyad strain sharing
- **Part IV: Systems Biology & Coupled Multi-Network Architectures**:
  - `vignette("coupled-networks")` — Cross-condition networks, 4 topological styles, 4-corner environmental heatmaps, and preservation testing
- **Part V: Publication Composites & Applied Case Studies**:
  - `vignette("case-study-atopic-dermatitis")` — Translational multi-omics case study in atopic dermatitis
  - `vignette("case-study-cancer-immunotherapy")` — Immuno-oncology clinical trial endpoint reporting
  - `vignette("recreate-paper")` — Published paper reproduction: SLE X-chromosome dysregulation (Soares et al., *Biol Sex Differ* 2025)
  - `vignette("recreate-nature-communications-polyps")` — Published paper reproduction: Granzyme K+ CD8+ T cells in nasal polyps and cross-tissue chronic inflammation (Sun et al., *Nat Commun* 2024)
  - `vignette("reproduce-nature-metabolism-microplastics")` — Published paper reproduction & audit: Nanoplastics-induced liver lipidomics, snRNA-seq, proteomics, and histology (*Nat Metab* 2026)
  - `vignette("microbiome-alpha-diversity")` — Microbiome alpha diversity meta-analysis: 7-figure publication suite across 5,217 samples (`type_pca_biplot`, `type_cld_violin`, vertical Spearman `type_dendrogram`)

---

## References

- **tinyplot** — formula-interface inspiration ([github.com/grantmcdermott/tinyplot](https://github.com/grantmcdermott/tinyplot))
- **ggsci** — journal palette inspiration ([nanx.me/ggsci](https://nanx.me/ggsci/))
- **survminer** — survival plotting engine
- **ComplexHeatmap** — heatmap engine for omics data

---

## License

MIT © 2026 Van Hung Huynh-Tran
