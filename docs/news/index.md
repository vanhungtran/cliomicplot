# Changelog

## cliomicplot 0.1.9

### Microbiome Alpha Diversity Meta-Analysis Suite & Publication Plot Types

- **PCA Loading Biplot
  ([`type_pca_biplot()`](https://vanhungtran.github.io/cliomicplot/reference/type_pca_biplot.md))**:
  Computes principal component loadings directly from a numeric feature
  matrix (or accepts precomputed loadings) and draws origin-anchored
  loading vectors colored by feature category with dashed zero
  crosshairs, haloed `ggrepel` labels, and automatic variance-explained
  axis labels and subtitles.

- **Dunn Post-Hoc CLD Violin-Boxplot
  ([`type_cld_violin()`](https://vanhungtran.github.io/cliomicplot/reference/type_cld_violin.md),
  [`cli_calc_cld()`](https://vanhungtran.github.io/cliomicplot/reference/cli_calc_cld.md))**:
  Computes Kruskal-Wallis omnibus tests ($`H`$, df, $`P`$, $`\eta^2`$)
  and tie-corrected Dunn’s post-hoc pairwise comparisons with BH-FDR
  adjustment in base R, assigning Compact Letter Display (CLD) pill
  badges above layered raindrop-violin-boxplot distributions with
  sample-size x-axis labels.

- **Enhanced Dendrogram & Clustered Correlation Heatmaps**:

  - [`type_dendrogram()`](https://vanhungtran.github.io/cliomicplot/reference/type_dendrogram.md)
    adds column-wise correlation distance (`dist_method = "spearman"` /
    `"pearson"` using $`1 - |r|`$), vertical orientation
    (`orientation = "vertical"`), category-colored leaf dots, and angled
    bold leaf labels.
  - [`type_correlation()`](https://vanhungtran.github.io/cliomicplot/reference/type_correlation.md)
    now clusters prior to triangle masking, supports
    `cluster_abs = TRUE` ($`1 - |r|`$), `hclust_method = "ward.D2"`, and
    `show_stars = FALSE` for clean high-dimensional matrices.

- **Bundled Alpha Diversity Meta-Analysis Dataset & Vignette**: Bundled
  `inst/extdata/microbiome_alpha_diversity.rds` (5,217 gut microbiome
  samples across 15 cohorts, 18 alpha diversity metrics, 5 16S rRNA
  hypervariable regions, and a 68-paper literature survey; BSD-3-Clause,
  MauroIb) with a full reproducible vignette
  (`vignettes/microbiome-alpha-diversity.Rmd`).

## cliomicplot 0.1.8

### Multi-Omics Bare Biomarker ORA & Longitudinal Trajectory Hypothesis Testing

- **Direct Biomarker Over-Representation Analysis
  ([`cli_calc_ora()`](https://vanhungtran.github.io/cliomicplot/reference/cli_calc_ora.md))**:
  Performs pathway enrichment directly from candidate biomarker gene or
  protein character vectors (e.g. `c("CCL17", "IL4R", "S100A7")`)
  without requiring raw count matrices or preliminary differential
  expression runs. Interfaces seamlessly with
  [`clusterProfiler::enrichGO()`](https://rdrr.io/pkg/clusterProfiler/man/enrichGO.html)
  across Biological Process (`BP`), Cellular Component (`CC`), and
  Molecular Function (`MF`) ontologies, mapping directly against
  `org.Hs.eg.db`.

- **Longitudinal Trajectory Hypothesis Testing & Confidence Intervals
  ([`type_trajectory()`](https://vanhungtran.github.io/cliomicplot/reference/type_trajectory.md))**:

  - `stat.test`: Supports pairwise tests (`"t.test"`, `"wilcox.test"`)
    with comparison brackets at each time point, or single omnibus
    repeated-measures ANOVA (`"anova"`, `"rm_anova"`, or
    `"kruskal.test"`) testing Treatment $`\times`$ Time interaction
    across the entire trial.
  - `stat.ci`: Overlays the 95% Confidence Interval of the treatment
    difference (`95% CI [lower, upper]`) directly in statistical
    annotation labels.
  - Confidence interval error bars & ribbons: `errorbar = "ci"` computes
    Student’s $`t`$ confidence interval crossbars on group means;
    `show_ci = TRUE` renders semi-transparent 95% CI ribbons along each
    trajectory line.
  - Native dispatch: `cliplot(..., stat.test = "t.test")` routes
    directly to
    [`type_trajectory()`](https://vanhungtran.github.io/cliomicplot/reference/type_trajectory.md)
    without requiring external plotting boilerplate.

- **Dynamic Correlation Trajectories Over Time
  ([`type_cor_trajectory()`](https://vanhungtran.github.io/cliomicplot/reference/type_cor_trajectory.md),
  [`cli_cor_diff_test()`](https://vanhungtran.github.io/cliomicplot/reference/cli_cor_diff_test.md))**:

  - `type_cor_trajectory`: Tracks how bivariate correlation (Pearson
    $`r`$ or Spearman $`\rho`$) changes across longitudinal visits,
    clinical milestones, or experimental time courses with exact Fisher
    $`z`$-transformed confidence interval crossbars
    (`ci_type = "errorbar"`), shaded ribbons (`ci_type = "ribbon"`), or
    both. Supports multi-arm comparisons with dodged aesthetics, $`r=0`$
    benchmark reference lines, and automated $`P`$-value / $`r`$ value
    annotations.
  - `cli_cor_diff_test`: Formally tests whether bivariate correlation
    significantly changes or decouples between two time points or
    between treatment arms using Fisher’s $`z`$ test statistic,
    returning exact two-sided $`P`$-values and 95% confidence intervals
    on $`\Delta r`$.

## cliomicplot 0.1.7

### Leakage-Controlled Machine Learning & Multi-Omics Drug Target Prioritization

- **Attribution Plots
  ([`type_attribution()`](https://vanhungtran.github.io/cliomicplot/reference/type_attribution.md),
  [`type_shapley()`](https://vanhungtran.github.io/cliomicplot/reference/type_attribution.md),
  [`type_stepwise()`](https://vanhungtran.github.io/cliomicplot/reference/type_attribution.md))**:
  Implements the attribution figure archetypes from leakage-controlled
  multi-omics and machine learning benchmarks (Liu et al. /
  `multiomics_paper`).
  - `style = "shapley"`: Exact Shapley value contributions across
    leakage mechanisms, data tiers, or genomic features, with horizontal
    orientation, baseline zero reference lines, and learner comparisons
    (e.g. HGB vs Logistic Regression).
  - `style = "stepwise"`: Sequential ablation staircase curves tracing
    metric decay (AUROC / Average Precision) across removal steps, with
    95% confidence intervals and exact step annotations.
  - `style = "contrast"`: Dual-regime attribution comparisons
    contrasting marginal gains when added to clean biological features
    versus marginal losses when removed from fully leaky pipelines.
- **Multi-Tier Model Benchmark Bar Charts
  ([`type_benchmark_bars()`](https://vanhungtran.github.io/cliomicplot/reference/type_benchmark_bars.md),
  [`type_benchmark()`](https://vanhungtran.github.io/cliomicplot/reference/type_benchmark_bars.md))**:
  Publication-standard tiered model comparison bar charts featuring:
  - Permutation null distribution reference bands
    (`null_band = c(lo, hi)`) rendered as neutral background ribbons
    (`#CFCECE`).
  - Whiskers with caps for 95% confidence intervals derived from
    group-jackknife or bootstrap resampling.
  - Dotted vertical tier separation lines (`group_sep_lines`)
    demarcating biological priors, druggability, research attention
    confounding, and label-containing tiers.
  - Linear AUROC and logarithmic AP lift scaling (`log_scale = TRUE`).
- **Benchmark Theme & Palettes
  ([`theme_cli_benchmark()`](https://vanhungtran.github.io/cliomicplot/reference/theme_cli_benchmark.md),
  palettes `"figures4papers"`, `"tier"`, `"leakage"`, `"benchmark"`)**:
  - Open L-frame axes with top and right spines removed, crisp black
    axis lines (`0.55 pt`), outward ticks (`3 pt`), clean white
    background without gridlines, and frameless legends.
  - Curated color palettes matching the 5 governance tiers: Biology
    (`#0F4D92`), Druggability (`#42949E`), Attention (`#9A4D8E`),
    Clinical outside-disease (`#E9A6A1`), and Label-containing
    (`#B64342`).

## cliomicplot 0.1.6

### Nature Aging Pathology Boxplots & Ecology Demographic Rainclouds

- **Nature Aging Pathology Boxplots (`type_nature_aging_boxplot()`,
  [`type_pathology_boxplot()`](https://vanhungtran.github.io/cliomicplot/reference/type_pathology_boxplot.md))**:
  Implements the Nature Aging / SciFig boxplot standard established in
  Yadav et al. 2026. Features category-colored outlines with low-alpha
  interior fill, bold black median crossbar (`#111111`, linewidth =
  0.85), paired mean trajectory connecting lines across conditions,
  arithmetic mean diamonds (shape = 23), dashed reference baseline
  ($`y = 0`$), subsampled background jitter for massive sample sizes,
  and two-line exact Unicode scientific significance annotations
  ($`***\text{ (P = }1.7 \times 10^{-9}\text{)}`$ or
  $`\text{n.s. (P = 0.55)}`$). Includes dedicated theme
  `theme_cli_nature_aging()` /
  [`theme_cli_nature()`](https://vanhungtran.github.io/cliomicplot/reference/theme_cli_nature.md).

- **Ecology & Demographic Viability Rainclouds
  ([`type_ecology_raincloud()`](https://vanhungtran.github.io/cliomicplot/reference/type_ecology_raincloud.md),
  [`type_half_boxed()`](https://vanhungtran.github.io/cliomicplot/reference/type_ecology_raincloud.md))**:
  Implements the half-boxed raincloud architecture for population
  viability analysis and ecology. Features left-nudged white-filled
  boxplots with thick category-colored borders and open square outlier
  glyphs (shape = 0), centered circular mean dots (shape = 16),
  right-facing half-violin density curves, horizontal replacement
  equilibrium reference lines ($`y = 1.0`$), automated two-line
  Student’s $`t`$ 95% Confidence Interval text summaries, and 4-sided
  boxed frame
  [`theme_cli_ecology()`](https://vanhungtran.github.io/cliomicplot/reference/theme_cli_ecology.md).
  Registered palettes: `ecology` and `reseeding`.

- **Enhanced Longitudinal Recovery Trajectories
  ([`type_trajectory()`](https://vanhungtran.github.io/cliomicplot/reference/type_trajectory.md))**:
  Substantially upgraded trajectory architecture supporting stratified
  multi-arm trials (e.g. Active Biologic vs. Placebo). Adds vertical
  standard error bars with horizontal crossbar caps
  (`show_errorbar = TRUE`, `errorbar = c("se", "ci", "sd", "none")`),
  circular mean markers with crisp white interior fill
  (`point_fill = "white"`), horizontal dodging across comparison arms,
  and milestone tracking across recovery time points.

- **Split-Half Dual-Condition Violins
  ([`type_split_violin()`](https://vanhungtran.github.io/cliomicplot/reference/type_split_violin.md))**:
  Back-to-back split violin densities highlighted by group color
  mapping, with inner dodged boxplots and within-tier statistical
  hypothesis testing with comparison bracket bars
  (`stat.test = "t.test"` / `"wilcox.test"`).

- **Nature Communications Case Study Vignette**: Added
  [`vignette("recreate-nature-communications-polyps")`](https://vanhungtran.github.io/cliomicplot/articles/recreate-nature-communications-polyps.md)
  detailing the complete replication of all 37 figure panels from Nature
  Communications (2024) 15:10413 (PMC11607458) spanning single-cell
  RNA-seq, clinical flow cytometry (95 donors), Visium HD spatial
  transcriptomics, in vitro functional secretome assays, and a
  cross-tissue inflammatory disease atlas.

## cliomicplot 0.1.5

### Systems Biology Networks & AI4SciFig Publication Standards

- **Cross-Network Architecture & Preservation Graphs
  ([`type_cross_network_graph()`](https://vanhungtran.github.io/cliomicplot/reference/type_cross_network_graph.md),
  [`cliplot_cross_network_graph()`](https://vanhungtran.github.io/cliomicplot/reference/cliplot_cross_network_graph.md))**:
  Multi-group network comparison for systems biology and multi-omics.
  Supports node-level topology with modular clusters, transparent convex
  hulls, intra-group edges, and conserved cross-links, as well as
  module-level ring architectures with member size scaling and
  cross-module preservation.

- **Coupled Modular Networks with Environmental Correlation Heatmaps
  ([`type_env_network()`](https://vanhungtran.github.io/cliomicplot/reference/type_env_network.md),
  [`cliplot_env_network()`](https://vanhungtran.github.io/cliomicplot/reference/cliplot_env_network.md))**:
  Multi-domain integration networks coupling a central circular
  co-occurrence network with 4 peripheral triangular correlation
  heatmaps of environmental, clinical, or host-associated indicators.
  Includes curved inter-domain links weighted by
  $`-\log_{10}(P\text{-value})`$, colored by correlation sign, with
  correlation digit badges and opaque white pills.

- **AI4SciFig Quality Assurance Audit
  ([`cli_scifig_qa()`](https://vanhungtran.github.io/cliomicplot/reference/cli_scifig_qa.md))**:
  Integrated publisher compliance checking against official journal
  specifications (Nature, Science, Cell, NEJM, Lancet). Audits physical
  dimensions, minimum font floors (\>= 5.0 pt), stroke hairline floors
  (\>= 0.25 pt), zero sign suppression (eliminating `-0.00` and `-.00`),
  and CVD color accessibility. Seamlessly integrated into
  `cli_save(qa = TRUE)`.

- **Publisher Presets & Zero Sign Suppression**: `preset = "nature"`
  parameter added to
  [`type_env_network()`](https://vanhungtran.github.io/cliomicplot/reference/type_env_network.md)
  and
  [`type_cross_network_graph()`](https://vanhungtran.github.io/cliomicplot/reference/type_cross_network_graph.md),
  enforcing font floors, stroke floors, and Wong (2011) / ColorBrewer
  colorblind-safe diverging palettes with neutral white midpoints.

### Microbial Genomics & mGWAS Figure Archetypes

- **Microbial GWAS & Genomics Manhattan Plot
  ([`type_manhattan()`](https://vanhungtran.github.io/cliomicplot/reference/type_manhattan.md),
  Archetype 27)**: Dedicated Manhattan plot builder supporting
  multi-chromosome host GWAS (with natural chromosome ordering, centered
  x-axis labels, and alternating hues) and single-contig microbial GWAS
  (mGWAS). Includes significance cutoff line, hit highlighting above
  threshold, and automatic non-overlapping variant labeling via
  `ggrepel`.

- **Differential Abundance Bubble Matrix
  ([`type_bubble_matrix()`](https://vanhungtran.github.io/cliomicplot/reference/type_bubble_matrix.md),
  Archetype 29)**: Two-dimensional dot plot encoding directional effect
  size (signed $`\log_2\text{FC}`$ or regression coefficient) as a
  zero-centered diverging color gradient, and significance
  ($`-\log_{10} q`$) as point radius across multiple anatomical sites,
  conditions, or clinical visits.

- **Longitudinal Transmission & Dyad Sharing Heatmap
  ([`type_sharing_heatmap()`](https://vanhungtran.github.io/cliomicplot/reference/type_sharing_heatmap.md),
  Archetype 28)**: Discrete matrix visualization for bacterial vertical
  transmission across mother-infant dyads or strain persistence between
  study visits (e.g. baseline infancy T1 versus 12 months T3).

- **New Clinical Metagenomics Vignette
  ([`vignette("microbiome-mgwas")`](https://vanhungtran.github.io/cliomicplot/articles/microbiome-mgwas.md))**:
  Demonstrates end-to-end clinical metagenomics and mGWAS workflows
  based on the VITALITY infant cohort: host *FLG* genetics vs SCORAD
  severity, differential abundance bubble matrix across anatomical
  sites, bacterial mGWAS Manhattan plot, and dyad strain transmission.

- **Documentation & Assets**: Cleaned encoding artifacts across
  documentation, added new figure panels to reference galleries, and
  updated deployment configuration to prevent broken image paths on
  GitHub Pages.

## cliomicplot 0.1.4

### Clinical Figure Archetypes & Publisher Compliance

- **Minimal Clinically Important Difference (MCID) Dumbbell Plot
  ([`type_mcid()`](https://vanhungtran.github.io/cliomicplot/reference/type_mcid.md),
  Archetype 1)**: Distinguish genuine clinical relevance from
  large-cohort nominal significance ($`P < 0.001`$). Connects observed
  treatment effect sizes to validated instrument MCID thresholds
  (e.g. DLQI = 4.0, EASI = 6.6), with point glyphs scaled by sample size
  ($`N_{\text{treated}}`$) and endpoints ordered by effect-to-MCID
  ratio.

- **Longitudinal Clinical Trajectories with Severity Bands
  ([`type_trajectory()`](https://vanhungtran.github.io/cliomicplot/reference/type_trajectory.md),
  Archetype 4)**: Visualizes patient-level clinical heterogeneity
  without spaghetti hairballs. Overlays semi-transparent individual
  trajectories onto shaded background clinical severity bands (Mild,
  Moderate, Severe), anchored by a bold group mean trajectory with
  confidence ribbon ($`95\%`$ CI / SE) and visit sample-size annotations
  ($`n = \dots`$).

- **Zero-Dependency Native KM & Cumulative Incidence
  ([`type_km()`](https://vanhungtran.github.io/cliomicplot/reference/type_km.md),
  Archetype 5)**: Completely removed the hard dependency on `survminer`.
  Driven by a native `ggplot2` + `survival` engine supporting cumulative
  incidence ($`[1 - S(t)] \times 100\%`$), landmark milestone callouts
  (`milestones = c(...)`) with exact percentages directly on the curve,
  aligned numbers-at-risk tables, median survival crosshairs, and
  log-rank $`p`$-values.

- **Clinical Oncology Swimmer Plot Enhancements
  ([`type_swimmer()`](https://vanhungtran.github.io/cliomicplot/reference/type_swimmer.md),
  Archetype 13)**: Added `ongoing` therapy indicator rendering
  arrowheads at the ends of timeline bars for patients remaining on
  therapy at database lock. Unified clinical event shape/color contracts
  and added duration annotations.

- **Publication Forest Plot Enhancements
  ([`type_forest()`](https://vanhungtran.github.io/cliomicplot/reference/type_forest.md),
  Archetype 9)**: Added alternating background row shading stripes
  (`stripe = TRUE`) to eliminate horizontal eye drift across wide
  canvases, unclipped confidence interval labels, zero-magnitude
  negative sign suppression (`-0.00` rounded to `0.00`), and
  meta-analysis pooled summary diamonds (`diamond = TRUE`).

- **SCI Full-Box Theme
  ([`theme_cli_scifig()`](https://vanhungtran.github.io/cliomicplot/reference/theme_cli_scifig.md),
  `clitheme("scifig")`)**: New publication theme adhering to SCI /
  Elsevier / IEEE journal visual requirements: 4 visible black spines,
  outward-facing tick marks, and subtle dashed reference grid.

- **Expanded Publisher Presets & Compliance Checks
  ([`cli_journal_size()`](https://vanhungtran.github.io/cliomicplot/reference/cli_journal_size.md),
  [`cli_save()`](https://vanhungtran.github.io/cliomicplot/reference/cli_save.md))**:
  Expanded to 9 verified publisher presets (Nature, Nature
  Communications, Science, Cell, JAMA, NEJM, The Lancet, PLOS, IEEE).
  Added arithmetic printable height verification, support for numeric
  columns (`1`, `1.5`, `2`), and submission format guidance (warning
  when raster PNG is supplied for Nature/Science final manuscripts).

- **Exported Standalone Theme Functions**: Exported first-class ggplot2
  themes
  [`theme_cli_nature()`](https://vanhungtran.github.io/cliomicplot/reference/theme_cli_nature.md),
  [`theme_cli_science()`](https://vanhungtran.github.io/cliomicplot/reference/theme_cli_science.md),
  [`theme_cli_cell()`](https://vanhungtran.github.io/cliomicplot/reference/theme_cli_cell.md),
  [`theme_cli_nejm()`](https://vanhungtran.github.io/cliomicplot/reference/theme_cli_nejm.md),
  [`theme_cli_lancet()`](https://vanhungtran.github.io/cliomicplot/reference/theme_cli_lancet.md),
  [`theme_cli_scifig()`](https://vanhungtran.github.io/cliomicplot/reference/theme_cli_scifig.md),
  [`theme_cli_bw()`](https://vanhungtran.github.io/cliomicplot/reference/theme_cli_bw.md),
  [`theme_cli_classic()`](https://vanhungtran.github.io/cliomicplot/reference/theme_cli_classic.md),
  [`theme_cli_minimal()`](https://vanhungtran.github.io/cliomicplot/reference/theme_cli_minimal.md),
  [`theme_cli_dark()`](https://vanhungtran.github.io/cliomicplot/reference/theme_cli_dark.md),
  [`theme_cli_showcase()`](https://vanhungtran.github.io/cliomicplot/reference/theme_cli_showcase.md),
  [`theme_cli_broadsheet()`](https://vanhungtran.github.io/cliomicplot/reference/theme_cli_broadsheet.md).

- **Complete Vignette Overhaul (Nature, Cell, Science Figure Design
  Language)**:

  - `journal-plots`: Showcases CNS design philosophy, isometric ROC
    curves, MCID dumbbells, trajectories with severity bands, KM
    milestone callouts, swimmer plots with ongoing therapy arrows,
    striped forest plots with summary diamonds, GSEA, UpSet, SCI
    full-box frames, and exact mm export.
  - `oncology`: Full end-to-end trial workflow featuring landmark
    milestones, cumulative incidence, RECIST waterfall and ongoing
    swimmer, MCID evaluation, and multi-panel composite assembly.
  - `themes-palettes`: Cataloging all 13 themes, open vs full-box frame
    guidelines, colorblind accessibility (Okabe-Ito, Paul Tol), and
    publisher canvas sizing.
  - `cliomicplot` & `volcano-plot`: Updated with modern clinical
    archetypes, two-tier volcano thresholds, and publication-ready
    export workflows.

## cliomicplot 0.1.3

### Recreating a published paper (SpaMTP, Nature Methods 2026)

- New `recreate-spamtp` vignette: regenerates key figures of the SpaMTP
  manuscript “SpaMTP: a framework for spatial metabolomics data
  integration and analysis” (DOI: 10.1038/s41592-026-03140-8) from the
  paper’s public datasets (mouse urinary bladder MALDI-MSI, Parkinson
  mouse brain Visium + MSI, human brain tumour pathways, spotted mouse
  liver).
- New reproducible build script `inst/extdata/build_spamtp_figures.R`;
  four 300-dpi Nature-style composites added to the README gallery
  (`man/figures/spamtp_fig{1..4}.png`): segmentation maps, spatial
  metabolite intensities, DEM/DEG/NES heatmaps, volcanoes, Visium PCA,
  pathway dot/bar plots and annotation QC.
- Processed datasets (CC-BY-4.0) are fetched from the SpaMTP Zenodo
  community on first run and cached as small analysis bundles at
  `inst/extdata/spamtp_paper/`.

### Robust ComplexHeatmap embedding

- [`type_heatmap()`](https://vanhungtran.github.io/cliomicplot/reference/type_heatmap.md)
  now embeds ComplexHeatmap output as a high-resolution raster instead
  of a captured grob. Captured grobs were silently dropped by
  `patchwork` composites when a neighbouring panel used a non-void
  theme, which blanked out heatmap tiles in multi-panel figures. All
  paper-figure heatmaps (SLE + SpaMTP) were regenerated with the fix.
- `png` added to `Suggests` (used to rasterize the ComplexHeatmap
  output). \# cliomicplot 0.1.2

### Recreating a published paper (Soares et al. 2025, Biology of Sex Differences)

- New `recreate-paper` vignette: regenerates the four main figures of
  “X-linked transcriptome dysregulation across immune cells in systemic
  lupus erythematosus” (DOI: 10.1186/s13293-025-00750-3) from the
  paper’s own supplementary tables, bundled at
  `inst/extdata/sle_paper/`.
- New reproducible build script `inst/extdata/build_sle_figures.R`; four
  300-dpi Nature-style composite figures added to the README gallery
  (`man/figures/sle_fig{1..4}.png`): X/A-ratio and XIST boxplots,
  volcano small multiples, mean-logFC and NES heatmaps, DIABLO F1/marker
  barplots, X/A-correlation heatmaps, and intercellular-correlation
  diverging bars.
- [`type_heatmap()`](https://vanhungtran.github.io/cliomicplot/reference/type_heatmap.md)
  gains a `legend_title` argument so the color-bar title can be set to
  e.g. “NES” or “logFC” instead of the default “Z-score”.

## cliomicplot 0.1.1

### New cnsplots-inspired plot types

- [`type_roc()`](https://vanhungtran.github.io/cliomicplot/reference/type_roc.md) -
  ROC curves with AUC in the legend; compare multiple
  biomarkers/predictors side by side (`rocplot` in cnsplots).
- [`type_gsea()`](https://vanhungtran.github.io/cliomicplot/reference/type_gsea.md) -
  GSEA-style enrichment dot plots ranking terms by an enrichment score,
  with FDR encoded in dot size and direction in color (`gseaplot` in
  cnsplots).
- [`type_upset()`](https://vanhungtran.github.io/cliomicplot/reference/type_upset.md) -
  ggplot2-based UpSet plots for set intersections; accepts a named list
  of sets or a binary membership data frame (`upsetplot`).
- [`type_venn()`](https://vanhungtran.github.io/cliomicplot/reference/type_venn.md) -
  Venn diagrams for 1-3 sets, built with ggplot2 (`vennplot`).
- [`type_slope()`](https://vanhungtran.github.io/cliomicplot/reference/type_slope.md) -
  slope plots / slopegraphs for paired before-after comparisons
  (`slopeplot`).
- [`type_confusion()`](https://vanhungtran.github.io/cliomicplot/reference/type_confusion.md) -
  confusion-matrix heatmaps with accuracy and Fisher exact test p-values
  (`confusionplot`).
- [`type_donut()`](https://vanhungtran.github.io/cliomicplot/reference/type_donut.md) -
  donut charts with optional center summary labels (`donutplot`).

### Publication-quality helpers

- [`cli_panel_label()`](https://vanhungtran.github.io/cliomicplot/reference/cli_panel_label.md) -
  bold A/B/C panel labels for multi-panel figures.
- [`cli_legend_out()`](https://vanhungtran.github.io/cliomicplot/reference/cli_legend_out.md) -
  move legends outside the plotting area.
- [`cli_journal_size()`](https://vanhungtran.github.io/cliomicplot/reference/cli_journal_size.md) -
  Nature/Science/Cell single-, 1.5-, and double-column figure widths in
  mm and inches.
- [`cli_save()`](https://vanhungtran.github.io/cliomicplot/reference/cli_save.md) -
  save figures at journal-reference widths and print DPI.

### Vignettes

- New `journal-plots` vignette: Nature/Cell/Science-quality figures
  (ROC, GSEA dot plot, UpSet, Venn, slope, confusion, donut) built from
  the bundled AD/PD proteomics, stroke time-course, and aging
  metabolomics data.

### Nature-style figure gallery

- All seven journal-style gallery figures regenerated at 300 dpi with
  Nature/Science/Cell typography: no in-figure titles, bold lowercase
  panel labels, black text on white, and thin black axes.
- New reproducible build script `inst/extdata/build_journal_figures.R`.

## cliomicplot 0.1.0

Initial development release.

### Features

- [`cliplot()`](https://vanhungtran.github.io/cliomicplot/reference/cliplot.md)
  plotting engine with formula, data.frame, matrix, and default methods,
  built on ggplot2.
- 40+ plot types spanning clinical (volcano, forest, Kaplan-Meier,
  waterfall, swimmer), omics (heatmap, PCA/MDS, MA, correlation,
  boxplot, violin), and general/creative visualizations.
- Journal-specific themes (`nature`, `science`, `nejm`, `lancet`,
  `cell`, …) via
  [`clitheme()`](https://vanhungtran.github.io/cliomicplot/reference/clitheme.md),
  plus custom theme registration.
- 55+ curated color palettes, including colorblind-safe options, exposed
  as drop-in ggplot2 scales.
- Built-in statistical annotations (`stat.test`) and markdown text
  rendering.

### Statistical safeguards

- Volcano plots now document the correct `-log10(p) ~ logFC` formula
  orientation; use an FDR-adjusted p-value column for the significance
  axis.
- `stat.test` emits a warning when \>2-group pairwise comparisons are
  shown without multiple-testing correction, and warns (instead of
  silently doing nothing) when the x-axis is continuous, no grouping
  variable is present, or fewer than two groups exist.
