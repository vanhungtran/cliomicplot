# Clinical Trials, Survival Analysis, and Oncology Trajectories

## Overview

This vignette demonstrates a complete oncology translational and
clinical data analysis workflow with **cliomicplot**, following figure
design standards from **Nature**, **Cell**, and **Science**:

1.  **Figure 1A** — Kaplan-Meier overall survival with landmark
    milestones (Nature / NEJM style)
2.  **Figure 1B** — Cumulative incidence $`[1 - S(t)]`$ for disease
    recurrence (Lancet Oncology style)
3.  **Figure 2** — Multivariable Cox regression forest plot with row
    stripes & summary diamond (Science style)
4.  **Figure 3A** — Waterfall plot of RECIST v1.1 best tumor response
5.  **Figure 3B** — Swimmer plot with ongoing therapy arrowheads &
    RECIST event glyphs (Cell style)
6.  **Figure 4** — Minimal Clinically Important Difference (MCID)
    dumbbell plot (Archetype 1)
7.  **Figure 5** — Longitudinal patient trajectories with clinical
    severity bands (Archetype 4)
8.  **Figure 6A** — Time-course proteomics across disease recovery
    stages
9.  **Figure 6B** — Multi-protein longitudinal trajectories
10. **Figure 6C** — Prism-style ANOVA boxplot with significance brackets
11. **Figure 7** — Industry clinical trial portfolio pipeline
12. **Figure 8** — Composite multi-panel assembly with `patchwork` and
    [`cli_panel_label()`](https://vanhungtran.github.io/cliomicplot/reference/cli_panel_label.md)
13. **Figure Export** — Journal trim sizing (`cli_journal_size`) and
    publication export (`cli_save`)

``` r

library(cliomicplot)
library(survival)
library(patchwork)
library(ggplot2)

# Set global defaults for publication styling
clipar(
  palette.qualitative = "nejm",
  stat.test           = NULL,
  file.res            = 600
)
```

------------------------------------------------------------------------

## Figure 1A: Kaplan-Meier Survival Curves with Landmark Milestones

In oncology clinical trials, reporting overall survival (OS) requires
both the step survival function and explicit landmark milestone rates
(e.g., 6-month, 1-year, and 2-year survival) with confidence intervals.

[`type_km()`](https://vanhungtran.github.io/cliomicplot/reference/type_km.md)
provides a zero-dependency native `ggplot2` engine with aligned
numbers-at-risk tables and landmark milestone annotations:

``` r

clitheme("nejm")

cliplot(Surv(time, status) ~ sex, data = lung,
        type = type_km(
          risk_table  = TRUE,
          pval        = TRUE,
          conf_int    = TRUE,
          median_line = TRUE,
          milestones  = c(180, 365, 730)
        ),
        palette  = "nejm",
        title    = "**Figure 1A** — Overall Survival Stratified by Sex",
        subtitle = "NCCTG Lung Cancer Trial (n = 228) with 6-mo, 1-yr, 2-yr Milestones",
        xlab     = "Time on Study (days)",
        ylab     = "Survival Probability",
        legend   = "top") +
  cli_markdown()
```

![](oncology_files/figure-html/fig1a-km-1.png)

### Key features demonstrated:

- Landmark milestones annotated directly on curves with percentage
  estimates and error bars
- Risk table aligned perfectly with x-axis ticks
- Drop lines indicating median overall survival time
- `clitheme("nejm")` for clean New England Journal of Medicine
  typography

------------------------------------------------------------------------

## Figure 1B: Cumulative Incidence $`[1 - S(t)]`$

When evaluating disease progression, toxicities, or adverse event rates,
clinical journals prefer cumulative incidence curves starting at 0% and
climbing toward 100%:

``` r

clitheme("lancet")

cliplot(Surv(time, status) ~ sex, data = lung,
        type = type_km(
          cumulative_incidence = TRUE,
          risk_table           = TRUE,
          pval                 = TRUE,
          conf_int             = TRUE,
          milestones           = c(180, 365)
        ),
        palette  = "lancet",
        title    = "**Figure 1B** — Cumulative Incidence of Death",
        subtitle = "NCCTG Lung Cohort — Landmark Milestones at 180 and 365 Days",
        xlab     = "Days Since Enrollment",
        ylab     = "Cumulative Incidence (%)",
        legend   = "top") +
  cli_markdown()
```

![](oncology_files/figure-html/fig1b-ci-1.png)

------------------------------------------------------------------------

## Figure 2: Multivariable Cox Regression Forest Plot

Forest plots summarize multivariable Cox proportional hazards models. In
Science and Lancet style: - Alternating subtle row stripes
(`stripe = TRUE`) guide the reader’s eye across wide canvases. - Pooled
summary estimates are highlighted with high-contrast diamond glyphs
(`diamond = TRUE`). - Odds/Hazard ratio estimates and 95% CIs are
aligned cleanly along the vertical axis.

``` r

# Fit Cox proportional hazards model
cox_fit <- coxph(Surv(time, status) ~ age + sex + ph.ecog + wt.loss, data = lung)
cox_sum <- summary(cox_fit)

# Prepare forest plot data frame
forest_df <- data.frame(
  Variable = c("Age (per year)", "Male vs. Female",
               "ECOG PS (per point)", "Weight loss (per lb)"),
  HR       = cox_sum$conf.int[, "exp(coef)"],
  CI_low   = cox_sum$conf.int[, "lower .95"],
  CI_high  = cox_sum$conf.int[, "upper .95"],
  P        = cox_sum$coefficients[, "Pr(>|z|)"]
)

clitheme("science")

cliplot(HR ~ Variable, data = forest_df,
        type = type_forest(
          ref_line    = TRUE,
          sort        = TRUE,
          point_size  = 4,
          ci_width    = 1.2,
          stripe      = TRUE,
          show_values = TRUE,
          sig_color   = "#E64B35",
          ns_color    = "#3C5488"
        ),
        title    = "**Figure 2** — Multivariable Cox Proportional Hazards Model",
        subtitle = "Overall Survival Hazard Ratios (95% CI) with Row Stripes",
        caption  = "NCCTG Advanced Lung Cancer (n = 228)") +
  cli_markdown()
```

![](oncology_files/figure-html/fig2-forest-1.png)

------------------------------------------------------------------------

## Figure 3A: Waterfall Plot — RECIST Best Tumor Response

In solid tumor trials, the waterfall plot displays the maximum percent
change in target lesion diameter relative to baseline for each
individual patient.

Standard RECIST v1.1 response cutoffs (+20% for Progressive Disease,
-30% for Partial Response) are indicated by dashed threshold lines:

``` r

set.seed(42)
n_pts <- 30

imtrial <- data.frame(
  Patient    = paste0("PT-", sprintf("%02d", 1:n_pts)),
  BestChange = sort(rnorm(n_pts, mean = -22, sd = 32)),
  BestResp   = sample(c("CR", "PR", "SD", "PD"), n_pts,
                      replace = TRUE, prob = c(0.10, 0.30, 0.35, 0.25)),
  Duration   = pmax(2, round(rnorm(n_pts, mean = 16, sd = 7), 1)),
  Ongoing    = sample(c(TRUE, FALSE), n_pts, replace = TRUE, prob = c(0.4, 0.6))
)

clitheme("broadsheet")

cliplot(BestChange ~ Patient, data = imtrial,
        type = type_waterfall(
          show_labels = FALSE,
          n_skip_label = 1,
          bar_width   = 0.72,
          response_thresholds = c("PD" = 20, "PR" = -30)
        ),
        title    = "**Figure 3A** — Best Tumor Response from Baseline (Waterfall)",
        subtitle = "RECIST v1.1 Thresholds: PD (+20%) and PR (-30%)",
        ylab     = "Best % Change in Target Lesions",
        legend   = "bottom") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 6.5)) +
  cli_markdown()
```

![](oncology_files/figure-html/fig3a-waterfall-1.png)

------------------------------------------------------------------------

## Figure 3B: Swimmer Plot with Ongoing Indicators & RECIST Events

Following **Clinical Archetype 13**, swimmer plots track patient
treatment timelines. Patients actively continuing therapy at database
lock are distinguished by arrowheads at their bar tips
(`ongoing = "Ongoing"`), and key clinical events are overlaid with
RECIST glyphs:

``` r

set.seed(123)
n_events_per_pt <- sample(1:3, n_pts, replace = TRUE)
events_list <- lapply(seq_len(n_pts), function(i) {
  n_ev <- n_events_per_pt[i]
  dur  <- imtrial$Duration[i]
  times <- sort(round(runif(n_ev, min = 0.5, max = pmax(1.0, dur - 0.8)), 1))
  ev_types <- sample(c("Progression", "AE", "Dose Reduction", "Response", "Surgery"),
                     n_ev, replace = TRUE, prob = c(0.25, 0.25, 0.20, 0.20, 0.10))
  data.frame(ID = imtrial$Patient[i], Time = times, Event = ev_types)
})
events_df <- do.call(rbind, events_list)

clitheme("cell")

cliplot(Duration ~ Patient, data = imtrial,
        type = type_swimmer(
          bar_fill      = "BestResp",
          ongoing       = "Ongoing",
          event_times   = events_df,
          show_duration = TRUE,
          bar_alpha     = 0.85,
          bar_linewidth = 4.0
        ),
        bar_palette = "jama",
        title   = "**Figure 3B** — Patient Treatment Trajectories (Swimmer)",
        subtitle = "Arrows indicate ongoing therapy at data lock | Overlay: RECIST Events",
        xlab    = "",
        ylab    = "Time on Study (months)",
        legend  = "bottom") +
  theme(axis.text.y = element_text(size = 7)) +
  cli_markdown()
```

![](oncology_files/figure-html/fig3b-swimmer-1.png)

------------------------------------------------------------------------

## Figure 4: Minimal Clinically Important Difference (MCID) Dumbbell Plot

In modern oncology and immunotherapy trials, statistical significance
($`P < 0.05`$) does not always equate to meaningful patient benefit.

The **MCID Dumbbell Plot** (**Clinical Archetype 1**) connects observed
clinical effect estimates to validated instrument MCID thresholds
(e.g. FACT-G, QLQ-C30, Pain NRS, DLQI), scaling point glyphs by sample
size ($`N_{\text{treated}}`$) and sorting endpoints by their
effect-to-MCID ratio:

``` r

mcid_oncology = data.frame(
  Endpoint = c("FACT-G QoL (Anti-PD1)", "Pain NRS (Analgesic Add-on)",
               "Fatigue Score (Exercise Co-care)", "QLQ-C30 Physical (Anti-PD1)",
               "Appetite Loss (Standard Care)"),
  Estimate = c(8.5, 3.4, 4.2, 11.2, 1.8),
  MCID     = c(5.0, 2.0, 3.0,  8.0, 4.0),
  N        = c(520, 380, 240,  510, 190),
  Category = c("Immunotherapy Exceeding MCID", "Adjuvant Exceeding MCID",
               "Supportive Care Exceeding MCID", "Immunotherapy Exceeding MCID",
               "Standard Care Below MCID")
)

clitheme("nature")

cliplot(Estimate ~ Endpoint, data = mcid_oncology,
        type = type_mcid(
          mcid          = "MCID",
          n_treated     = "N",
          category      = "Category",
          sort_by_ratio = TRUE
        ),
        title    = "**Figure 4** — Minimal Clinically Important Difference (MCID) Evaluation",
        subtitle = "Comparing observed clinical effects to validated instrument thresholds",
        xlab     = "Absolute Effect Estimate (|estimate|)") +
  cli_markdown()
```

![](oncology_files/figure-html/fig4-mcid-1.png)

------------------------------------------------------------------------

## Figure 5: Longitudinal Trajectories with Clinical Severity Bands

Patient biomarkers and clinical scores exhibit substantial
between-subject variability.

The **Longitudinal Trajectory Plot** (**Clinical Archetype 4**) overlays
semi-transparent individual patient profiles onto shaded reference
severity bands (e.g., Mild, Moderate, Severe), anchored by a bold group
mean ribbon and sample size callouts ($`n = \dots`$):

``` r

set.seed(42)
n_patients = 20
visits = c("Baseline", "Cycle 2", "Cycle 4", "Cycle 6", "Follow-up")
traj_df = expand.grid(Patient = paste0("PT-", sprintf("%02d", 1:n_patients)), Visit = visits)

# Simulate circulating biomarker decline under effective targeted therapy
base_vals = rep(runif(n_patients, 55, 90), each = length(visits))
decay_vals = rep(c(0, 15, 32, 48, 55), times = n_patients)
noise = rnorm(nrow(traj_df), mean = 0, sd = 5)
traj_df$Marker = pmax(2, pmin(100, base_vals - decay_vals + noise))

clitheme("science")

cliplot(Marker ~ Visit | Patient, data = traj_df,
        type = type_trajectory(
          severity_bands  = list(Normal = c(0, 25), Elevated = c(25, 50), Critical = c(50, 100)),
          severity_colors = c(Normal = "#E8F8F5", Elevated = "#FEF9E7", Critical = "#FADBD8"),
          show_mean       = TRUE,
          show_ci         = TRUE,
          show_n          = TRUE
        ),
        title    = "**Figure 5** — Longitudinal Biomarker Response Trajectories",
        subtitle = "Circulating Tumor Protein Dynamics with Severity Stratification",
        ylab     = "Tumor Biomarker Concentration (ng/mL)") +
  theme(plot.margin = margin(5.5, 22, 5.5, 5.5, "pt")) +
  cli_markdown()
```

![](oncology_files/figure-html/fig5-trajectory-1.png)

------------------------------------------------------------------------

## Figure 5B: Multi-Arm Trial Trajectories with Statistical Testing & Confidence Intervals

[`type_trajectory()`](https://vanhungtran.github.io/cliomicplot/reference/type_trajectory.md)
supports multi-arm longitudinal cohorts with automated statistical
testing and confidence intervals: - **Pairwise Between-Arm Comparisons
(`stat.test = "t.test"`, `stat.ci = TRUE`)**: Evaluates differences at
each visit and places comparison brackets with formatted $`P`$-values
and 95% Confidence Intervals of the difference. - **Confidence Interval
Options (`show_ci = TRUE`, `errorbar = "ci"`)**: Overlays 95% CI shaded
ribbons and Student’s $`t`$ CI crossbars. - **Repeated-Measures ANOVA
(`stat.test = "anova"`)**: Renders a single omnibus bracket across the
complete time course testing Treatment $`\times`$ Time interaction.

``` r

set.seed(42)
n_per_arm <- 20
trial_visits <- c("Baseline", "Week 2", "Week 4", "Week 8", "Recovery")
arms <- c("Placebo", "Biologic (300mg)")

df_trial <- expand.grid(
  Subject = paste0("S_", sprintf("%03d", 1:(n_per_arm * 2))),
  Visit   = trial_visits
)
df_trial$Treatment <- factor(
  ifelse(as.numeric(gsub("S_", "", df_trial$Subject)) <= n_per_arm, "Placebo", "Biologic (300mg)"),
  levels = arms
)
df_trial$Visit <- factor(df_trial$Visit, levels = trial_visits)

eff_map <- c("Baseline" = 0, "Week 2" = -8, "Week 4" = -18, "Week 8" = -28, "Recovery" = -32)
df_trial$Score <- 55 + rnorm(nrow(df_trial), 0, 5.5)
is_bio <- df_trial$Treatment == "Biologic (300mg)"
for (v in trial_visits) {
  mask <- is_bio & (df_trial$Visit == v)
  df_trial$Score[mask] <- df_trial$Score[mask] + eff_map[v] + rnorm(sum(mask), 0, 3.5)
}

clitheme("nature")

cliplot(
  Score ~ Visit | Treatment,
  data = df_trial,
  type = type_trajectory(
    show_ci        = TRUE,
    show_errorbar  = TRUE,
    errorbar       = "ci",
    errorbar_width = 0.15,
    errorbar_lwd   = 0.85,
    point_shape    = 21,
    point_size     = 3.4,
    point_fill     = "white",
    dodge          = 0.16,
    severity_bands = NULL,
    stat.test      = "t.test",
    stat.label     = "p.nature",
    stat.ci        = TRUE
  ),
  palette = "nature",
  theme   = "nature",
  title   = "**Figure 5B** — Multi-Arm Trajectory with 95% CIs and Pairwise Testing",
  subtitle = "Biologic vs Placebo with 95% CI ribbons, CI error bars, and difference CIs",
  xlab    = "Study Visit / Timeline",
  ylab    = "Clinical Severity Score (Points)"
) +
  cli_markdown()
```

![](oncology_files/figure-html/fig5b-trajectory-ci-1.png)

------------------------------------------------------------------------

## Figure 5C: Longitudinal Correlation Trajectories & Dynamic Associations Over Time

In longitudinal clinical and oncology trials, tracking the co-regulation
between circulating biomarkers (e.g. ctDNA, LDH, or circulating
cytokines) and radiological tumor burden or clinical endpoints across
visits evaluates whether the biological relationship changes or
decouples under therapy.

`cliomicplot` provides
[`type_cor_trajectory()`](https://vanhungtran.github.io/cliomicplot/reference/type_cor_trajectory.md)
to compute and render correlation trajectories directly from
longitudinal bivariate data: - **Fisher $`z`$-Transformed Confidence
Intervals**: Calculates exact 95% CIs via Fisher’s $`z`$ transformation
($`r \to z = \frac{1}{2}\ln\frac{1+r}{1-r}`$,
$`\text{SE}_z = 1/\sqrt{n-3}`$ for Pearson, or Bonett & Wright 2000 for
Spearman). - **Multi-Arm Comparison**: Tracks correlation trends across
treatment arms (e.g. Biologic vs Placebo) with dodged crossbars and
semi-transparent ribbons. - **Reference Zero Line**: Anchors neutral
correlation ($`r = 0`$) with a dashed horizontal benchmark. -
**Hypothesis Testing (`cli_cor_diff_test`)**: Formally evaluates whether
correlation changes significantly between visits ($`P < 0.001`$).

``` r

set.seed(42)
n_per_arm <- 35
visits <- c("Baseline", "Week 2", "Week 4", "Week 8", "Recovery")

df_cor_trial <- list()
for (arm in c("Placebo", "Biologic (300mg)")) {
  target_cors <- if (arm == "Placebo") {
    c(Baseline = 0.78, "Week 2" = 0.76, "Week 4" = 0.74, "Week 8" = 0.72, Recovery = 0.70)
  } else {
    c(Baseline = 0.80, "Week 2" = 0.55, "Week 4" = 0.32, "Week 8" = 0.10, Recovery = -0.08)
  }
  for (v in visits) {
    rho <- target_cors[v]
    z1 <- rnorm(n_per_arm)
    z2 <- rho * z1 + sqrt(1 - rho^2) * rnorm(n_per_arm)
    df_cor_trial[[length(df_cor_trial) + 1]] <- data.frame(
      Subject     = paste0(arm, "_", sprintf("%03d", 1:n_per_arm)),
      Treatment   = arm,
      Visit       = factor(v, levels = visits),
      ctDNA       = round(5.0 + 1.2 * z1, 2),
      TumorBurden = round(65 + 14 * z2, 1)
    )
  }
}
df_cor_trial <- do.call(rbind, df_cor_trial)

clitheme("nature")

cliplot(
  TumorBurden ~ ctDNA | Visit,
  data    = df_cor_trial,
  type    = type_cor_trajectory(
    method         = "pearson",
    conf_level     = 0.95,
    ci_type        = "both",
    point_size     = 3.4,
    dodge          = 0.18,
    show_r         = TRUE,
    show_p         = TRUE,
    ref_line       = 0,
    y_limits       = c(-0.45, 1.15)
  ),
  palette = "nature",
  theme   = "nature",
  title   = "**Figure 5C** — Longitudinal Correlation Trajectory: ctDNA vs Tumor Burden",
  subtitle = "Fisher z-transformed 95% CIs demonstrating biomarker-endpoint decoupling under Biologic",
  xlab    = "Study Milestone / Timeline",
  ylab    = "Pearson Correlation (r)"
) +
  cli_markdown()
```

![](oncology_files/figure-html/fig5c-cor-trajectory-1.png)

``` r

# Formal test for correlation decoupling: Baseline vs Recovery in Biologic arm
bio_bl <- df_cor_trial[df_cor_trial$Treatment == "Biologic (300mg)" & df_cor_trial$Visit == "Baseline", ]
bio_rc <- df_cor_trial[df_cor_trial$Treatment == "Biologic (300mg)" & df_cor_trial$Visit == "Recovery", ]

r_bl <- cor(bio_bl$ctDNA, bio_bl$TumorBurden)
r_rc <- cor(bio_rc$ctDNA, bio_rc$TumorBurden)

cli_cor_diff_test(r1 = r_bl, r2 = r_rc, n1 = nrow(bio_bl), n2 = nrow(bio_rc))
#> --- Correlation Difference Test (Fisher z) ---
#> Delta r (r2 - r1) : -0.8639
#> Z statistic       : -4.6506
#> P-value (2-sided) : 3.310e-06
#> 95% CI of diff    : [-0.9292, -0.5867]
```

------------------------------------------------------------------------

## Figure 6A: Time-Course Translational Proteomics

Using real **xOmicsShiny StrokeBrain_TimeCourse** data to visualize
protein expression trajectories across 5 recovery time points in
ischemic stroke (StrkIp), sham surgery (ShamIp), and naive control
(StrkC):

``` r

# Helper to resolve bundled package data
resolve_data = function(filename) {
  pkg_path = system.file("extdata", filename, package = "cliomicplot")
  if (pkg_path != "" && file.exists(pkg_path)) return(pkg_path)
  fallback = file.path("..", "inst", "extdata", filename)
  if (file.exists(fallback)) return(fallback)
  fallback2 = file.path("inst", "extdata", filename)
  if (file.exists(fallback2)) return(fallback2)
  stop("Cannot find data file: ", filename)
}

# Load stroke time-course proteomics
stroke_env = new.env()
load(resolve_data("StrokeBrain_TimeCourse.RData"), envir = stroke_env)

# Merge gene symbols
stroke_long = merge(stroke_env$data_long,
                    stroke_env$ProteinGeneName[, c("UniqueID", "Gene.Name")],
                    by = "UniqueID", all.x = TRUE)

# Select Mpeg1 (macrophage/microglia activation marker) and identify individual replicates
mpeg1 = subset(stroke_long, Gene.Name == "Mpeg1")
mpeg1$Day = as.numeric(mpeg1$conc)
mpeg1$Treatment = mpeg1$treatment
mpeg1 = mpeg1[order(mpeg1$Treatment, mpeg1$Day, mpeg1$sampleid), ]
mpeg1$Individual = paste0(mpeg1$Treatment, "_Mouse", ave(seq_len(nrow(mpeg1)), mpeg1$Treatment, mpeg1$Day, FUN = seq_along))

clitheme("science")

cliplot(expr ~ Day | Treatment, data = mpeg1,
        group   = "Individual",
        type    = type_lines(linewidth = 1.1, add_points = TRUE, point_size = 2.2),
        palette = "jco",
        title   = "**Figure 6A** — Mpeg1 Macrophage Marker Time Course",
        subtitle = "Stroke Brain Proteomics — Individual Mouse Replicate Trajectories (Days 1–28)",
        xlab    = "Days Post-Onset",
        ylab    = "Protein Expression (LFQ Intensity)") +
  cli_markdown()
```

![](oncology_files/figure-html/fig6a-timecourse-1.png)

------------------------------------------------------------------------

## Figure 6B: Multi-Protein Longitudinal Trajectories

Tracking 6 key neuro-inflammatory markers across ischemic injury
progression:

``` r

immune_genes = c("Mpeg1", "C1qa", "C3", "Trem2", "Tyrobp", "Itgam")
immune_data = subset(stroke_long, Gene.Name %in% immune_genes & treatment == "StrkIp")
immune_data$Day = as.numeric(immune_data$conc)

immune_means = aggregate(expr ~ Gene.Name + Day, data = immune_data, FUN = mean, na.rm = TRUE)

clitheme("nature")

cliplot(expr ~ Day | Gene.Name, data = immune_means,
        type = type_lines(linewidth = 1.1),
        palette = "lancet",
        title   = "**Figure 6B** — Immune Protein Dynamics (Ischemic Model)",
        subtitle = "Mean LFQ across 5 time points in the damaged hemisphere",
        ylab    = "Mean LFQ Intensity",
        legend  = "right") +
  cli_markdown()
```

![](oncology_files/figure-html/fig6b-multiprotein-1.png)

------------------------------------------------------------------------

## Figure 6C: Prism-Style Boxplot with ANOVA

Using **xOmicsShiny AgingHFCD_Metabolomics** data to compare metabolite
levels across four experimental groups with statistical annotations:

``` r

aging_env = new.env()
load(resolve_data("AgingHFCD_Metabolomics.RData"), envir = aging_env)

# Select top DE metabolites and assign clinical labels
top_mets = head(unique(aging_env$results_long$UniqueID[aging_env$results_long$Adj.P.Value < 0.01]), 4)
met_data = subset(aging_env$data_long, UniqueID %in% top_mets)
met_data$Group = factor(met_data$group,
                        levels = c("Young_CD", "Old_CD", "Young_HF", "Old_HF"),
                        labels = c("Young+CD", "Old+CD", "Young+HF", "Old+HF"))

clitheme("scifig")

cliplot(expr ~ Group | Group, data = met_data,
        facet = ~ UniqueID,
        type = type_boxplot(
          add_jitter   = TRUE,
          jitter_width = 0.20
        ),
        stat.test = "anova",
        stat.label = "p.signif",
        palette = "jco",
        title   = "**Figure 6C** — Metabolite Levels by Age × Diet Group",
        subtitle = "Top 4 DE metabolites | One-way ANOVA with significance stars",
        xlab    = "Experimental Group",
        ylab    = "Metabolite Abundance (log2)",
        legend  = "none") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 7.5)) +
  cli_markdown()
```

![](oncology_files/figure-html/fig6c-anova-1.png)

------------------------------------------------------------------------

## Figure 7: Clinical Trials Pipeline — Stacked Bar Chart

[`type_trials()`](https://vanhungtran.github.io/cliomicplot/reference/type_trials.md)
visualizes oncology drug development portfolios categorized by clinical
trial phase:

``` r

pipeline <- data.frame(
  company = rep(c("AstraZeneca", "Roche", "MSD", "Lilly", "Hengrui",
                  "Sanofi", "Novartis", "BMS", "J&J", "Pfizer", "AbbVie"),
                each = 5),
  phase   = rep(c("I", "I/II", "II", "II/III", "III"), 11),
  n       = c(4,3,24,0,32, 10,8,21,0,19, 4,2,30,1,15, 6,3,15,0,17,
              15,0,15,0,8, 7,0,14,0,16, 8,3,7,0,17, 7,5,14,1,6,
              6,2,7,0,14, 9,2,10,0,6, 4,3,4,0,15)
)

phase_colors <- c(
  "I"      = "#F8D95C", "I/II"   = "#D69B3C", "II"     = "#A7BA91",
  "II/III" = "#B76348", "III"    = "#123F2A"
)

phase_text_colors <- c(
  "I"      = "#333333", "I/II"   = "#FFFFFF", "II"     = "#333333",
  "II/III" = "#FFFFFF", "III"    = "#FFFFFF"
)

clitheme("cli_bw")

cliplot(n ~ company | phase, data = pipeline,
        type = type_trials(
          segment_colors      = phase_colors,
          segment_text_colors = phase_text_colors,
          label_threshold     = 3
        ),
        title    = "**Figure 7** — Oncology Pipeline Activity by Development Phase",
        subtitle = "Global Pharmaceutical Portfolios with ≥ 25 Active Clinical Trials",
        caption  = "Source: Citeline Annual Clinical Trial Report")
```

![](oncology_files/figure-html/fig7-trials-1.png)

------------------------------------------------------------------------

## Figure 8: Nature / Cell Multi-Panel Composite Assembly

Premier journals mandate unified composite figures with standardized
bold panel labels (**a**, **b** or **A**, **B**) and synchronized
typography:

``` r

p_waterfall <- cliplot(BestChange ~ Patient, data = imtrial,
                       type = type_waterfall(
                         show_labels  = FALSE,
                         n_skip_label = 1,
                         bar_width    = 0.65
                       ),
                       theme = "cell",
                       title = "Best Tumor Response") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 6.0)) +
  cli_panel_label("a")

p_swimmer <- cliplot(Duration ~ Patient, data = imtrial,
                     type = type_swimmer(
                       bar_fill      = "BestResp",
                       ongoing       = "Ongoing",
                       event_times   = events_df,
                       bar_linewidth = 3.6
                     ),
                     theme = "cell", bar_palette = "jama",
                     title = "Treatment Duration & Events") +
  theme(axis.text.y = element_text(size = 6.5)) +
  cli_panel_label("b")

p_waterfall + p_swimmer +
  plot_layout(widths = c(1, 1.25)) +
  plot_annotation(
    title   = "**Figure 8** — RECIST Response Assessment in Phase II Immunotherapy",
    caption = "Simulated trial data: 30 evaluable patients | Arrows indicate ongoing therapy at data lock",
    theme   = ggplot2::theme(plot.title = ggtext::element_markdown(face = "bold", size = 13))
  )
```

![](oncology_files/figure-html/fig8-composite-1.png)

------------------------------------------------------------------------

## Journal Dimensions & Publication-Ready Export

When submitting to major scientific publishers, figure canvas dimensions
must match exact column widths in millimeters.

[`cli_journal_size()`](https://vanhungtran.github.io/cliomicplot/reference/cli_journal_size.md)
provides presets for 9 premier publishers:

``` r

# Check Nature and Cell submission dimensions
cat("Nature 2-column width:", cli_journal_size("nature", 2)$width_mm, "mm\n")
#> Nature 2-column width: 183 mm
cat("Cell 2-column width:  ", cli_journal_size("cell", 2)$width_mm, "mm\n")
#> Cell 2-column width:   180 mm
cat("Science 2-column width:", cli_journal_size("science", 2)$width_mm, "mm\n")
#> Science 2-column width: 183 mm
```

Export individual figures with
[`cli_save()`](https://vanhungtran.github.io/cliomicplot/reference/cli_save.md)
to verify format compliance and embed fonts:

``` r

# Nature full-width composite figure export
p_comp = p_waterfall + p_swimmer
cli_save(p_comp, "Figure_8_Nature.pdf", journal = "nature", columns = 2, height_mm = 120)

# Cell single-column KM milestone export
p_km = cliplot(Surv(time, status) ~ sex, data = lung,
               type = type_km(milestones = c(180, 365)), theme = "cell")
cli_save(p_km, "Figure_1_Cell.pdf", journal = "cell", columns = 1, height_mm = 85)
```

------------------------------------------------------------------------

## Summary

In this oncology vignette, we demonstrated:

1.  **[`type_km()`](https://vanhungtran.github.io/cliomicplot/reference/type_km.md)**:
    Survival curves with landmark milestone percentage dots and aligned
    numbers-at-risk.
2.  **Cumulative Incidence**: Mode for time-to-recurrence and adverse
    events.
3.  **[`type_forest()`](https://vanhungtran.github.io/cliomicplot/reference/type_forest.md)**:
    Cox model hazard ratios with alternating row stripes and
    meta-analysis diamond.
4.  **[`type_waterfall()`](https://vanhungtran.github.io/cliomicplot/reference/type_waterfall.md)**:
    RECIST best percentage change from baseline with response
    thresholds.
5.  **[`type_swimmer()`](https://vanhungtran.github.io/cliomicplot/reference/type_swimmer.md)**:
    Patient timelines with ongoing therapy arrows and RECIST event
    glyphs.
6.  **[`type_mcid()`](https://vanhungtran.github.io/cliomicplot/reference/type_mcid.md)**:
    Minimal clinically important difference dumbbell plots (Archetype
    1).
7.  **[`type_trajectory()`](https://vanhungtran.github.io/cliomicplot/reference/type_trajectory.md)**:
    Longitudinal profiles with clinical severity bands and sample size
    callouts (Archetype 4).
8.  **Multi-panel layout & export**: Exact journal millimeter trim sizes
    with
    [`cli_journal_size()`](https://vanhungtran.github.io/cliomicplot/reference/cli_journal_size.md)
    and
    [`cli_save()`](https://vanhungtran.github.io/cliomicplot/reference/cli_save.md).

``` r

# Reset global settings
clitheme()
clipar(palette.qualitative = "jco", stat.test = NULL)
```
