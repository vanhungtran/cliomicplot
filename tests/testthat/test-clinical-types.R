# ===========================================================================
# Clinical & omics type tests: boxplot, violin, volcano, PCA, MA, correlation
# forest, KM, waterfall, swimmer, heatmap
# ===========================================================================

# ---- boxplot ----

test_that("type_boxplot works without grouping", {
  p <- cliplot(Sepal.Length ~ 1, data = iris, type = "boxplot")
  expect_s3_class(p, "ggplot")
})

test_that("type_boxplot works with grouping", {
  p <- cliplot(Sepal.Length ~ Species, data = iris, type = "boxplot")
  expect_s3_class(p, "ggplot")

  # Verify by string name lookup
  p_str <- cliplot(Sepal.Length ~ Species, data = iris, by = "Species", type = "boxplot", palette = "nature")
  expect_s3_class(p_str, "ggplot")
  d_str <- ggplot2::layer_data(p_str, 1)
  expect_equal(length(unique(d_str$fill)), 3)

  # Verify auto-grouping by categorical x when by is omitted
  p_auto <- cliplot(Sepal.Length ~ Species, data = iris, type = "boxplot", palette = "nature")
  expect_s3_class(p_auto, "ggplot")
  d_auto <- ggplot2::layer_data(p_auto, 1)
  expect_equal(length(unique(d_auto$fill)), 3)

  # Verify continuous numeric x dodges discrete levels cleanly without overlap
  p_num <- cliplot(len ~ dose | supp, data = ToothGrowth, type = "boxplot", palette = "jco")
  expect_s3_class(p_num, "ggplot")
  d_num <- ggplot2::layer_data(p_num, 1)
  expect_equal(nrow(d_num), 6) # 3 doses * 2 supplements
})

# ---- violin ----

test_that("type_violin works with grouping", {
  p <- cliplot(Sepal.Length ~ Species, data = iris, type = "violin")
  expect_s3_class(p, "ggplot")

  # Verify continuous numeric x dodges discrete levels cleanly in violin
  p_vnum <- cliplot(len ~ dose | supp, data = ToothGrowth, type = "violin", palette = "jco")
  expect_s3_class(p_vnum, "ggplot")
  d_vnum <- ggplot2::layer_data(p_vnum, 1)
  expect_equal(length(unique(d_vnum$group)), 6)
})

# ---- PCA ----

test_that("type_pca works from data frame", {
  p <- cliplot(iris[, 1:4], type = "pca", by = iris$Species)
  expect_s3_class(p, "ggplot")
})

test_that("type_pca works with ellipses", {
  p <- cliplot(iris[, 1:4],
               type = type_pca(add_ellipse = TRUE, ellipse_level = 0.95),
               by = iris$Species)
  expect_s3_class(p, "ggplot")
})

test_that("type_pca works with sample labels", {
  p <- cliplot(iris[, 1:4],
               type = type_pca(add_ellipse = FALSE, label_samples = TRUE),
               by = iris$Species)
  expect_s3_class(p, "ggplot")
})

test_that("type_pca works from pre-computed scores", {
  pca_res <- prcomp(iris[, 1:4], center = TRUE, scale. = TRUE)
  scores  <- as.data.frame(pca_res$x)
  scores$Species <- iris$Species
  p <- cliplot(PC2 ~ PC1, data = scores, by = scores$Species, type = "points")
  expect_s3_class(p, "ggplot")
})

# ---- volcano ----

test_that("type_volcano works", {
  set.seed(42)
  de_data <- data.frame(
    logFC  = rnorm(1000, 0, 0.5),
    PValue = 10^-runif(1000, 0, 8)
  )
  p <- cliplot(-log10(PValue) ~ logFC, data = de_data, type = "volcano")
  expect_s3_class(p, "ggplot")
})

test_that("type_volcano works with custom cutoffs", {
  set.seed(42)
  de_data <- data.frame(
    logFC  = rnorm(500, 0, 0.5),
    PValue = 10^-runif(500, 0, 8)
  )
  p <- cliplot(-log10(PValue) ~ logFC, data = de_data,
               type = type_volcano(pval_cutoff = 0.001, fc_cutoff = 1.5))
  expect_s3_class(p, "ggplot")
})

# ---- MA plot ----

test_that("type_ma works", {
  set.seed(123)
  ma_data <- data.frame(
    baseMean       = 10^runif(500, 0, 5),
    log2FoldChange = rnorm(500, 0, 0.5),
    padj           = runif(500)
  )
  p <- cliplot(log2FoldChange ~ baseMean, data = ma_data, type = "ma")
  expect_s3_class(p, "ggplot")
})

# ---- correlation ----

test_that("type_correlation works", {
  p <- cliplot(mtcars[, 1:5], type = "correlation")
  expect_s3_class(p, "ggplot")
})

test_that("type_correlation works with lower triangle", {
  p <- cliplot(mtcars[, 1:5],
               type = type_correlation(type = "lower", add_coef = TRUE))
  expect_s3_class(p, "ggplot")
})

test_that("type_correlation supports custom and adaptive axis/legend sizing", {
  p <- cliplot(mtcars,
               type = type_correlation(
                 type            = "lower",
                 axis_text_size  = 6,
                 axis_text_angle = 90,
                 tile_border_width = 0.2,
                 legend_barheight = 40
               ))
  expect_s3_class(p, "ggplot")
  expect_equal(p$theme$axis.text.x$size, 6)
  expect_equal(p$theme$axis.text.y$size, 6)
  expect_equal(p$theme$axis.text.x$angle, 90)
})

# ---- forest ----

test_that("type_forest works", {
  forest_data <- data.frame(
    Variable = c("Age", "Sex", "Stage"),
    HR = c(1.5, 2.0, 3.5),
    CI_low = c(1.1, 1.3, 2.0),
    CI_high = c(2.0, 3.0, 6.0),
    P = c(0.01, 0.003, 0.5)
  )
  p <- cliplot(HR ~ Variable, data = forest_data, type = "forest")
  expect_s3_class(p, "ggplot")
})

# ---- KM ----

test_that("type_km works with survival data", {
  skip_if_not_installed("survival")
  library(survival)
  lung <- survival::lung
  p <- cliplot(Surv(time, status) ~ sex, data = lung, type = "km")
  expect_true(is(p, "ggplot") || is(p, "patchwork") || is(p, "ggsurvplot") ||
              is(p, "gtable") || is.list(p))
})

# ---- waterfall ----

test_that("type_waterfall works", {
  set.seed(42)
  n_pts <- 20
  imtrial <- data.frame(
    Patient    = paste0("P-", sprintf("%03d", 1:n_pts)),
    BestChange = sort(rnorm(n_pts, mean = -15, sd = 25)),
    BestResp   = sample(c("CR", "PR", "SD", "PD"), n_pts, replace = TRUE),
    stringsAsFactors = FALSE
  )
  p <- cliplot(BestChange ~ Patient, data = imtrial, type = "waterfall")
  expect_s3_class(p, "ggplot")
})

# ---- swimmer ----

test_that("type_swimmer works", {
  set.seed(42)
  n_pts <- 15
  swim_data <- data.frame(
    Patient  = paste0("P-", sprintf("%03d", 1:n_pts)),
    Duration = pmax(1, round(rnorm(n_pts, mean = 12, sd = 5), 1)),
    BestResp = sample(c("CR", "PR", "SD", "PD"), n_pts, replace = TRUE),
    stringsAsFactors = FALSE
  )
  p <- cliplot(Duration ~ Patient, data = swim_data, type = "swimmer")
  expect_s3_class(p, "ggplot")
})

# ---- heatmap ----

test_that("type_heatmap works with matrix", {
  mat <- matrix(rnorm(100), nrow = 10)
  rownames(mat) <- paste0("Gene", 1:10)
  colnames(mat) <- paste0("Sample", 1:10)
  p <- cliplot(mat, type = "heatmap")
  expect_true(is(p, "ggplot") || is(p, "gtable") || is.list(p))
})

# ---- Clinical Archetype 1: MCID Dumbbell ----

test_that("type_mcid works (Archetype 1)", {
  mcid_df <- data.frame(
    Endpoint = c("EASI", "DLQI", "SCORAD", "POEM"),
    Estimate = c(9.2, 5.8, 4.1, 1.2),
    MCID     = c(6.6, 4.0, 8.7, 3.4),
    N        = c(420, 395, 210, 150),
    Category = c("SoC Exceeding", "SoC Exceeding", "SoC Below", "Concomitant Below")
  )
  p <- cliplot(Estimate ~ Endpoint, data = mcid_df, type = type_mcid(mcid = "MCID", n_treated = "N"))
  expect_s3_class(p, "ggplot")

  # Via string type
  p2 <- cliplot(Estimate ~ Endpoint, data = mcid_df, type = "mcid")
  expect_s3_class(p2, "ggplot")
})

# ---- Clinical Archetype 4: Longitudinal Trajectory ----

test_that("type_trajectory works with severity bands (Archetype 4)", {
  set.seed(42)
  n_pts <- 10
  visits <- c("BL", "M3", "M6", "M12")
  traj_df <- expand.grid(Patient = paste0("Pt_", 1:n_pts), Visit = visits)
  traj_df$Score <- pmax(0, pmin(80, rnorm(nrow(traj_df), mean = 40, sd = 15)))

  p <- cliplot(Score ~ Visit | Patient, data = traj_df, type = "trajectory")
  expect_s3_class(p, "ggplot")

  # With custom bands and string alias
  p2 <- cliplot(Score ~ Visit | Patient, data = traj_df,
                type = type_trajectory(show_mean = TRUE, show_ci = TRUE, show_n = TRUE))
  expect_s3_class(p2, "ggplot")

  # Multi-arm recovery trajectory with standard error bars
  traj_df$Arm <- factor(ifelse(as.numeric(gsub("Pt_", "", traj_df$Patient)) <= 5, "Placebo", "Biologic"))
  p3 <- cliplot(
    Score ~ Visit | Arm,
    data = traj_df,
    type = type_trajectory(
      show_errorbar  = TRUE,
      errorbar       = "se",
      errorbar_width = 0.15,
      point_shape    = 21,
      point_fill     = "white",
      dodge          = 0.18,
      severity_bands = NULL
    ),
    palette = "nature",
    theme   = "nature"
  )
  expect_s3_class(p3, "ggplot")
  b3 <- ggplot2::ggplot_build(p3)
  expect_true(length(b3$data) >= 3) # lines, errorbars, points

  # Statistical testing per visit (pairwise t-test and ANOVA)
  p4 <- cliplot(
    Score ~ Visit | Arm,
    data = traj_df,
    type = type_trajectory(stat.test = "t.test", stat.label = "p.nature", errorbar = "se")
  )
  expect_s3_class(p4, "ggplot")
  b4 <- ggplot2::ggplot_build(p4)
  expect_true(length(b4$data) >= 5) # lines, errorbars, points, brackets, labels

  p5 <- cliplot(
    Score ~ Visit | Arm,
    data = traj_df,
    type = type_trajectory(stat.test = "anova", stat.label = "p.format", errorbar = "se")
  )
  expect_s3_class(p5, "ggplot")
})

# ---- Clinical Archetype 5: KM Cumulative Incidence & Milestones ----

test_that("type_km works with cumulative incidence and landmark milestones", {
  skip_if_not_installed("survival")
  lung <- survival::lung

  # Cumulative incidence with landmark milestones
  p_cuminc <- cliplot(Surv(time, status) ~ sex, data = lung,
                      type = type_km(cumulative_incidence = TRUE, milestones = c(180, 365)))
  expect_true(is(p_cuminc, "ggplot") || is(p_cuminc, "patchwork"))

  # Survival with median drop lines and milestones
  p_surv <- cliplot(Surv(time, status) ~ sex, data = lung,
                    type = type_km(median_line = TRUE, conf_int = TRUE, milestones = c(365, 730)))
  expect_true(is(p_surv, "ggplot") || is(p_surv, "patchwork"))
})

# ---- Clinical Archetype 13: Swimmer with Ongoing Indicator ----

test_that("type_swimmer works with ongoing indicator", {
  set.seed(42)
  n_pts <- 12
  swim_df <- data.frame(
    Patient  = paste0("P-", sprintf("%03d", 1:n_pts)),
    Duration = pmax(2, round(rnorm(n_pts, mean = 14, sd = 4), 1)),
    BestResp = sample(c("CR", "PR", "SD", "PD"), n_pts, replace = TRUE),
    Ongoing  = sample(c(TRUE, FALSE), n_pts, replace = TRUE),
    stringsAsFactors = FALSE
  )
  events <- data.frame(
    ID    = sample(swim_df$Patient, 15, replace = TRUE),
    Time  = round(runif(15, 1, 12), 1),
    Event = sample(c("Progression", "AE", "Dose Reduction"), 15, replace = TRUE)
  )

  p <- cliplot(Duration ~ Patient, data = swim_df,
               type = type_swimmer(bar_fill = "BestResp", ongoing = "Ongoing",
                                   event_times = events, show_duration = TRUE))
  expect_s3_class(p, "ggplot")
})

# ---- Clinical Archetype 9: Forest Plot with Alternating Stripes & Diamonds ----

test_that("type_forest works with alternating stripes and summary diamond", {
  f_df <- data.frame(
    Variable = c("Trial A", "Trial B", "Trial C", "Pooled Meta-Analysis"),
    HR = c(0.72, 0.65, 0.81, 0.71),
    CI_low = c(0.55, 0.48, 0.62, 0.59),
    CI_high = c(0.94, 0.88, 1.05, 0.85),
    P = c(0.015, 0.006, 0.11, 0.0003),
    is_summary = c(FALSE, FALSE, FALSE, TRUE)
  )

  p <- cliplot(HR ~ Variable, data = f_df,
               type = type_forest(stripe = TRUE, diamond = TRUE, show_values = TRUE))
  expect_s3_class(p, "ggplot")
})

test_that("type_bubble_heatmap works with proper axis orientation and sizing", {
  test_df <- data.frame(
    Gene = rep(c("TP53", "EGFR", "BRCA1"), each = 2),
    Condition = rep(c("Treated", "Control"), 3),
    FC = c(2.1, 0.4, 1.8, 0.9, 0.2, 3.0),
    PVal = c(4.5, 1.2, 3.8, 2.1, 0.8, 5.2)
  )
  p <- cliplot(Gene ~ Condition, data = test_df, by = test_df$FC,
               type = type_bubble_heatmap(label_threshold = 1.5, max_size = 9),
               extra_data = list(fill = test_df$PVal))
  expect_s3_class(p, "ggplot")
  expect_equal(p$theme$axis.text.x$angle, 45)
})

# ---- Journal Themes & Presets ----

test_that("theme_cli_scifig and clitheme('scifig') work", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
    ggplot2::geom_point() +
    theme_cli_scifig()
  expect_s3_class(p, "ggplot")

  # Via clitheme
  clitheme("scifig")
  p2 <- cliplot(mpg ~ wt, data = mtcars)
  expect_s3_class(p2, "ggplot")
  clitheme() # Reset
})

test_that("cli_journal_size supports 9 journal publisher presets", {
  journals <- c("nature", "natcomms", "science", "cell", "jama", "nejm", "lancet", "plos", "ieee")
  for (j in journals) {
    sz <- cli_journal_size(j, "single")
    expect_true(sz$width_mm > 50 && sz$width_mm < 100)
    expect_true(sz$width_in > 0)
    expect_true(sz$height_in > 0)
    expect_equal(sz$journal, j)
  }
  # Aliases
  expect_equal(cli_journal_size("nature communications", "double")$journal, "natcomms")
  expect_equal(cli_journal_size("plos one", "single")$journal, "plos")
})

# ---- Correlation Trajectory Over Time ----

test_that("type_cor_trajectory works with raw longitudinal data and precomputed tables", {
  set.seed(42)
  n_pts <- 20
  visits <- c("Baseline", "Week 4", "Week 8")
  df_list <- lapply(visits, function(v) {
    data.frame(
      Subject = paste0("S", 1:n_pts),
      Visit   = factor(v, levels = visits),
      Biomark = rnorm(n_pts, 5, 1),
      Score   = rnorm(n_pts, 50, 10)
    )
  })
  df_raw <- do.call(rbind, df_list)

  # Formula dispatch
  p1 <- cliplot(Score ~ Biomark | Visit, data = df_raw, type = "cor_trajectory")
  expect_s3_class(p1, "ggplot")

  p2 <- cliplot(Score ~ Biomark | Visit, data = df_raw,
                type = type_cor_trajectory(method = "spearman", ci_type = "both"))
  expect_s3_class(p2, "ggplot")

  # Correlation difference test
  diff_res <- cli_cor_diff_test(r1 = 0.80, r2 = 0.10, n1 = 40, n2 = 40)
  expect_s3_class(diff_res, "cli_cor_test")
  expect_true(diff_res$p_value < 0.001)
  expect_equal(diff_res$delta_r, -0.70)
})

