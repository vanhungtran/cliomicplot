test_that("type_pca_biplot computes loadings and draws arrows with categories", {
  p <- cliplot(
    iris[, 1:4],
    type = type_pca_biplot(
      feature_groups = c(
        Sepal.Length = "Sepal", Sepal.Width = "Sepal",
        Petal.Length = "Petal", Petal.Width = "Petal"
      ),
      feature_labels = c(
        Sepal.Length = "Sepal L", Sepal.Width = "Sepal W",
        Petal.Length = "Petal L", Petal.Width = "Petal W"
      )
    ),
    theme = "nature",
    title = "Iris PCA Biplot"
  )
  expect_s3_class(p, "ggplot")

  # Alias dispatch
  p2 <- cliplot(iris[, 1:4], type = "pca_biplot")
  expect_s3_class(p2, "ggplot")
})

test_that("cli_calc_cld and type_cld_violin compute Kruskal-Wallis and Dunn CLD", {
  cld_res <- cli_calc_cld(iris$Sepal.Length, iris$Species)
  expect_s3_class(cld_res, "cli_cld")
  expect_true(cld_res$kruskal$p_value < 1e-10)
  expect_equal(nrow(cld_res$letters), 3L)
  expect_equal(nrow(cld_res$pairwise), 3L)
  expect_true(all(nzchar(cld_res$letters$letter)))

  p <- cliplot(
    Sepal.Length ~ Species,
    data  = iris,
    type  = type_cld_violin(max_points_per_group = 40),
    theme = "nature"
  )
  expect_s3_class(p, "ggplot")

  p2 <- cliplot(Sepal.Length ~ Species, data = iris, type = "cld_violin")
  expect_s3_class(p2, "ggplot")
})

test_that("type_dendrogram supports vertical Spearman correlation distance clustering", {
  p <- cliplot(
    mtcars[, 1:6],
    type = type_dendrogram(
      dist_method   = "spearman",
      hclust_method = "ward.D2",
      orientation   = "vertical",
      leaf_groups   = c(mpg = "Eff", cyl = "Eng", disp = "Eng", hp = "Eng", drat = "Gear", wt = "Mass")
    ),
    theme = "nature"
  )
  expect_s3_class(p, "ggplot")
})

test_that("type_correlation supports cluster_abs, ward.D2, and show_stars = FALSE", {
  p <- cliplot(
    mtcars[, 1:6],
    type = type_correlation(
      method        = "spearman",
      type          = "full",
      cluster       = TRUE,
      cluster_abs   = TRUE,
      hclust_method = "ward.D2",
      show_diag     = TRUE,
      show_stars    = FALSE
    ),
    theme = "nature"
  )
  expect_s3_class(p, "ggplot")
})
