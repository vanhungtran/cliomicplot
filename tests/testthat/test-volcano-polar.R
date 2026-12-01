test_that("type_volcano supports volcano3d color_concept, label_top, and show_counts", {
  set.seed(1)
  df <- data.frame(
    log2FC = c(rnorm(40, 0, 0.4), rnorm(10, 2.5, 0.3), rnorm(10, -2.5, 0.3)),
    padj   = c(runif(40, 0.1, 1), runif(20, 1e-6, 1e-3)),
    row.names = paste0("Gene_", 1:60)
  )

  p_v3d <- cliplot(
    -log10(padj) ~ log2FC,
    data = df,
    type = type_volcano(
      pval_cutoff   = 0.05,
      fc_cutoff     = 1.0,
      color_concept = "volcano3d",
      label_top     = 3,
      show_counts   = TRUE,
      size_by_sig   = TRUE
    )
  )
  expect_s3_class(p_v3d, "ggplot")

  p_sig <- cliplot(
    -log10(padj) ~ log2FC,
    data = df,
    type = type_volcano(
      pval_cutoff   = 0.05,
      fc_cutoff     = 1.0,
      color_concept = "significance",
      label_top     = 2
    )
  )
  expect_s3_class(p_sig, "ggplot")
})

test_that("cli_calc_polar, type_volcano_polar, and cliplot_volcano3d work on 3-class matrix and contrasts", {
  set.seed(42)
  outcome <- factor(rep(c("A", "B", "C"), each = 8))
  mat <- matrix(rnorm(24 * 30), nrow = 24, ncol = 30)
  colnames(mat) <- paste0("Gene_", 1:30)
  mat[1:8, 1:5]   <- mat[1:8, 1:5] + 3.0
  mat[9:16, 6:10] <- mat[9:16, 6:10] + 3.0
  mat[1:16, 11:13] <- mat[1:16, 11:13] + 2.8

  pol <- cli_calc_polar(data = mat, outcome = outcome, pcutoff = 0.05, fc_cutoff = 0.5)
  expect_s3_class(pol, "cli_polar")
  expect_equal(length(pol$scheme), 7L)
  expect_true(any(pol$df$sector != "NS"))

  p_polar <- cliplot(data = pol, type = type_volcano_polar(label_top = 2))
  expect_s3_class(p_polar, "ggplot")

  p_3d_static <- cliplot_volcano3d(pol, interactive = FALSE)
  expect_s3_class(p_3d_static, "ggplot")

  if (requireNamespace("plotly", quietly = TRUE)) {
    p_3d_plotly <- cliplot_volcano3d(pol, interactive = TRUE)
    expect_s3_class(p_3d_plotly, "plotly")
  }
})
