# ===========================================================================
# cliomicplot: Violin-Boxplot with Compact Letter Display (CLD) Pill Badges
# Kruskal-Wallis omnibus test + Dunn's BH-FDR post-hoc rank-sum test + CLD
# ===========================================================================

#' Compute Kruskal-Wallis Test, Dunn's Post-Hoc Comparisons, and Compact Letters
#'
#' @description
#' Performs an omnibus Kruskal-Wallis rank-sum test (with effect size
#' \eqn{\eta^2 = (H - k + 1) / (N - k)}), followed by Dunn's pairwise post-hoc
#' \eqn{z}-tests with tie correction and multiple-testing adjustment (default
#' Benjamini-Hochberg FDR). Assigns Compact Letter Display (CLD) group letters
#' such that groups sharing any letter do not differ significantly at
#' \code{alpha}.
#'
#' @param y Numeric response vector.
#' @param group Factor or character grouping vector (at least 2 groups).
#' @param p_adjust_method Character string passed to \code{\link[stats]{p.adjust}}
#'   (default \code{"BH"}).
#' @param alpha Numeric significance threshold for separating groups (default 0.05).
#'
#' @return A list of class \code{"cli_cld"} containing:
#' \itemize{
#'   \item \code{kruskal}: List with \code{statistic} (\eqn{H}), \code{df},
#'     \code{p_value}, \code{eta2}, and \code{n}.
#'   \item \code{pairwise}: Data frame of all pairwise Dunn comparisons with
#'     \code{comparison}, \code{group1}, \code{group2}, \code{z}, \code{p_raw},
#'     \code{p_adj}, and \code{significant}.
#'   \item \code{letters}: Data frame with \code{group}, \code{letter},
#'     \code{n}, \code{median}, and \code{max_y}.
#' }
#'
#' @export
#' @examples
#' res <- cli_calc_cld(iris$Sepal.Length, iris$Species)
#' print(res)
cli_calc_cld = function(y, group, p_adjust_method = "BH", alpha = 0.05) {
  keep <- !is.na(y) & !is.na(group) & is.finite(y)
  y <- as.numeric(y[keep])
  grp_raw <- group[keep]
  lvl <- if (is.factor(grp_raw)) levels(droplevels(grp_raw)) else unique(as.character(grp_raw))
  grp <- factor(as.character(grp_raw), levels = lvl)

  k <- length(lvl)
  N <- length(y)
  if (k < 2L) {
    stop("cli_calc_cld requires at least 2 non-empty groups.", call. = FALSE)
  }

  # 1. Omnibus Kruskal-Wallis test
  kw <- stats::kruskal.test(y ~ grp)
  H_stat <- unname(as.numeric(kw$statistic))
  df_kw  <- unname(as.numeric(kw$parameter))
  p_kw   <- unname(as.numeric(kw$p.value))
  eta2   <- max(0, (H_stat - k + 1) / (N - k))

  # 2. Dunn's post-hoc test (exact tie-corrected variance)
  ranks <- rank(y, ties.method = "average")
  tie_counts <- table(ranks)
  tie_counts <- tie_counts[tie_counts > 1L]
  tie_term <- if (length(tie_counts) > 0L) {
    sum(as.numeric(tie_counts)^3 - as.numeric(tie_counts)) / (12 * (N - 1))
  } else {
    0
  }
  base_var <- (N * (N + 1) / 12) - tie_term

  n_g <- as.numeric(table(grp))
  names(n_g) <- lvl
  mean_r <- tapply(ranks, grp, mean)

  pair_rows <- list()
  sig_mat <- matrix(TRUE, nrow = k, ncol = k, dimnames = list(lvl, lvl))

  for (i in seq_len(k - 1L)) {
    for (j in seq.int(i + 1L, k)) {
      g1 <- lvl[i]
      g2 <- lvl[j]
      se_ij <- sqrt(base_var * (1 / n_g[g1] + 1 / n_g[g2]))
      z_ij <- if (se_ij > 0) (mean_r[g1] - mean_r[g2]) / se_ij else 0
      p_raw <- 2 * stats::pnorm(abs(z_ij), lower.tail = FALSE)
      pair_rows[[length(pair_rows) + 1L]] <- data.frame(
        comparison = paste(g1, "-", g2),
        group1     = g1,
        group2     = g2,
        z          = unname(z_ij),
        p_raw      = unname(p_raw),
        stringsAsFactors = FALSE
      )
    }
  }
  pw <- do.call(rbind, pair_rows)
  pw$p_adj <- stats::p.adjust(pw$p_raw, method = p_adjust_method)
  pw$significant <- pw$p_adj < alpha

  for (idx in seq_len(nrow(pw))) {
    if (isTRUE(pw$significant[idx])) {
      sig_mat[pw$group1[idx], pw$group2[idx]] <- FALSE
      sig_mat[pw$group2[idx], pw$group1[idx]] <- FALSE
    }
  }

  # 3. Assign Compact Letter Display (CLD)
  if (requireNamespace("multcompView", quietly = TRUE)) {
    # multcompLetters expects TRUE = NOT significantly different (same letter)
    cld_vec <- multcompView::multcompLetters(sig_mat)$Letters[lvl]
  } else {
    cld_vec <- .assign_cld_cliques(sig_mat)[lvl]
  }

  med_g <- tapply(y, grp, stats::median)
  max_g <- tapply(y, grp, max)

  letters_df <- data.frame(
    group  = factor(lvl, levels = lvl),
    letter = unname(as.character(cld_vec)),
    n      = unname(as.integer(n_g[lvl])),
    median = unname(as.numeric(med_g[lvl])),
    max_y  = unname(as.numeric(max_g[lvl])),
    stringsAsFactors = FALSE
  )

  structure(
    list(
      kruskal  = list(statistic = H_stat, df = df_kw, p_value = p_kw, eta2 = eta2, n = N),
      pairwise = pw,
      letters  = letters_df,
      alpha    = alpha,
      p_adjust = p_adjust_method
    ),
    class = "cli_cld"
  )
}

# Pure-R Bron-Kerbosch maximal clique solver for Compact Letter Display
.assign_cld_cliques = function(non_sig_mat) {
  nodes <- rownames(non_sig_mat)
  k <- length(nodes)
  cliques <- list()

  bk <- function(R, P, X) {
    if (length(P) == 0L && length(X) == 0L) {
      cliques[[length(cliques) + 1L]] <<- R
      return(invisible(NULL))
    }
    P_iter <- P
    for (v in P_iter) {
      nbrs <- which(non_sig_mat[v, ] & seq_len(k) != v)
      bk(c(R, v), intersect(P, nbrs), intersect(X, nbrs))
      P <- setdiff(P, v)
      X <- c(X, v)
    }
  }
  bk(integer(0), seq_len(k), integer(0))

  # Order cliques by first node appearance
  ord <- order(vapply(cliques, min, integer(1)))
  cliques <- cliques[ord]

  alphabet <- c(letters, LETTERS)
  res <- rep("", k)
  names(res) <- nodes
  for (ci in seq_along(cliques)) {
    ltr <- alphabet[((ci - 1L) %% length(alphabet)) + 1L]
    for (v in cliques[[ci]]) {
      res[v] <- paste0(res[v], ltr)
    }
  }
  res
}

#' @export
print.cli_cld = function(x, ...) {
  cat("--- Kruskal-Wallis & Dunn Post-Hoc CLD ---\n")
  cat(sprintf(
    "Kruskal-Wallis H = %.2f, df = %d, P = %.3e, eta^2 = %.3f (N = %d)\n",
    x$kruskal$statistic, as.integer(x$kruskal$df), x$kruskal$p_value,
    x$kruskal$eta2, as.integer(x$kruskal$n)
  ))
  cat(sprintf("Post-hoc: Dunn's test (%s adjusted, alpha = %.2f)\n\n", x$p_adjust, x$alpha))
  print(x$letters, row.names = FALSE)
  invisible(x)
}

#' Publication Violin-Boxplot with Dunn CLD Pill Badges
#'
#' @description
#' Renders a multi-layer categorical distribution plot combining jittered
#' subsampled raindrops, a translucent symmetric violin, a crisp white interior
#' IQR boxplot, and Compact Letter Display (CLD) pill badges computed from
#' Kruskal-Wallis + Dunn's post-hoc test (BH-FDR adjusted). Automatically
#' annotates sample sizes \code{(n = ...)} on x-axis ticks and omnibus test
#' statistics (\eqn{H}, \eqn{P}, \eqn{\eta^2}) in the caption.
#'
#' @param p_adjust_method Multiple-testing correction for Dunn's post-hoc test
#'   (default \code{"BH"}).
#' @param alpha Significance level for CLD letter separation (default 0.05).
#' @param max_points_per_group Maximum jittered points drawn per group to prevent
#'   overplotting in large cohorts (default 120; set \code{Inf} for all points).
#' @param point_size Size of background jittered raindrops (default 0.8).
#' @param point_alpha Transparency of jittered raindrops (default 0.28).
#' @param jitter_width Horizontal jitter spread (default 0.16).
#' @param violin_alpha Transparency of violin fill (default 0.42).
#' @param violin_width Width of violin polygons (default 0.75).
#' @param trim Logical. Trim violin tails to data range (default \code{FALSE}).
#' @param box_width Width of inner white boxplot (default 0.18).
#' @param show_cld Logical. Display CLD pill badges above each group (default \code{TRUE}).
#' @param cld_y Optional numeric y-position for CLD pill badges. If \code{NULL},
#'   placed automatically above the upper violin extent.
#' @param cld_size Font size of CLD pill badge letters (default 3.3).
#' @param show_n Logical. Append \code{(n = ...)} to x-axis category labels (default \code{TRUE}).
#' @param show_kw_caption Logical. If \code{TRUE} (default) and no custom caption
#'   is supplied, formats Kruskal-Wallis \eqn{H}, df, \eqn{P}, and \eqn{\eta^2}.
#' @param show_cld_subtitle Logical. If \code{TRUE} (default) and no custom
#'   subtitle is supplied, explains the Dunn CLD letter convention.
#' @param group_colors Optional named color vector overriding the palette.
#' @param seed Random seed for deterministic jitter and subsampling (default 42).
#'
#' @return A \code{cliplot_type} object for use with \code{\link{cliplot}}.
#'
#' @export
#' @examples
#' \dontrun{
#' cliplot(Sepal.Length ~ Species, data = iris,
#'         type = type_cld_violin(),
#'         title = "Sepal Length Across Iris Species")
#' }
type_cld_violin = function(
    p_adjust_method      = "BH",
    alpha                = 0.05,
    max_points_per_group = 120L,
    point_size           = 0.8,
    point_alpha          = 0.28,
    jitter_width         = 0.16,
    violin_alpha         = 0.42,
    violin_width         = 0.75,
    trim                 = FALSE,
    box_width            = 0.18,
    show_cld             = TRUE,
    cld_y                = NULL,
    cld_size             = 3.3,
    show_n               = TRUE,
    show_kw_caption      = TRUE,
    show_cld_subtitle    = TRUE,
    group_colors         = NULL,
    seed                 = 42L
) {
  cliplot_type(
    name = "cld_violin",
    data = function(settings, ...) {
      x_raw <- settings$x
      y_raw <- settings$y
      if (is.null(x_raw) || is.null(y_raw)) {
        stop("type_cld_violin requires both x (group) and y (numeric value), e.g., cliplot(Value ~ Group, ...).", call. = FALSE)
      }

      keep <- !is.na(x_raw) & !is.na(y_raw) & is.finite(as.numeric(y_raw))
      x_clean <- x_raw[keep]
      y_clean <- as.numeric(y_raw[keep])
      lvl <- if (is.factor(x_clean)) levels(droplevels(x_clean)) else unique(as.character(x_clean))
      x_fac <- factor(as.character(x_clean), levels = lvl)

      df <- data.frame(
        ..group.. = x_fac,
        ..value.. = y_clean,
        stringsAsFactors = FALSE
      )

      cld_res <- cli_calc_cld(df$..value.., df$..group.., p_adjust_method = p_adjust_method, alpha = alpha)

      # Subsample raindrops per group cleanly
      set.seed(seed)
      pts_list <- lapply(split(df, df$..group..), function(chunk) {
        if (is.finite(max_points_per_group) && nrow(chunk) > max_points_per_group) {
          chunk[sample.int(nrow(chunk), max_points_per_group), , drop = FALSE]
        } else {
          chunk
        }
      })
      pts_df <- do.call(rbind, pts_list)

      settings$cld_data          <- df
      settings$cld_pts           <- pts_df
      settings$cld_res           <- cld_res
      settings$cld_group_colors  <- group_colors
      settings$cld_point_size    <- point_size
      settings$cld_point_alpha   <- point_alpha
      settings$cld_jitter_width  <- jitter_width
      settings$cld_violin_alpha  <- violin_alpha
      settings$cld_violin_width  <- violin_width
      settings$cld_trim          <- trim
      settings$cld_box_width     <- box_width
      settings$cld_show_cld      <- show_cld
      settings$cld_y             <- cld_y
      settings$cld_size          <- cld_size
      settings$cld_show_n        <- show_n
      settings$cld_seed          <- seed

      # Format subtitle and caption if not supplied
      if (isTRUE(show_cld_subtitle) && is.null(settings$subtitle)) {
        settings$subtitle <- sprintf(
          "Letters: Dunn's post-hoc test (%s adjustment, P < %g). Groups sharing letters are not significantly different.",
          p_adjust_method, alpha
        )
      }
      if (isTRUE(show_kw_caption) && is.null(settings$caption)) {
        kw <- cld_res$kruskal
        p_str <- if (kw$p_value < 1e-3) {
          parts <- strsplit(sprintf("%.2e", kw$p_value), "e")[[1]]
          exp_n <- as.character(as.integer(parts[2]))
          sups  <- c("-" = "\u207b", "0" = "\u2070", "1" = "\u00b9", "2" = "\u00b2",
                     "3" = "\u00b3", "4" = "\u2074", "5" = "\u2075", "6" = "\u2076",
                     "7" = "\u2077", "8" = "\u2078", "9" = "\u2079")
          exp_sup <- paste0(vapply(strsplit(exp_n, "")[[1]], function(ch) sups[[ch]] %||% ch, character(1)), collapse = "")
          sprintf("%s \u00d7 10%s", parts[1], exp_sup)
        } else {
          sprintf("%.3f", kw$p_value)
        }
        settings$caption <- sprintf(
          "Kruskal-Wallis H = %.1f, df = %d, P = %s, \u03b7\u00b2 = %.3f",
          kw$statistic, as.integer(kw$df), p_str, kw$eta2
        )
      }
    },

    draw = function(data, mapping, settings, ...) {
      df      <- settings$cld_data
      pts_df  <- settings$cld_pts
      cld_res <- settings$cld_res
      lvl     <- levels(df$..group..)
      k       <- length(lvl)

      # Resolve colors
      pal_vals <- settings$cld_group_colors
      if (is.null(pal_vals)) {
        pal_nm <- settings$palette %||% "okabe_ito"
        if (is.character(pal_nm) && length(pal_nm) == 1L) {
          if (identical(pal_nm, "okabe_ito") && k <= 6L) {
            pal_vals <- c("#CC79A7", "#009E73", "#0072B2", "#E69F00", "#D55E00", "#56B4E9")[seq_len(k)]
          } else {
            pal_vals <- get_cli_palette(pal_nm, k)
          }
        } else if (is.character(pal_nm)) {
          pal_vals <- rep_len(pal_nm, k)
        } else {
          pal_vals <- c("#CC79A7", "#009E73", "#0072B2", "#E69F00", "#D55E00", "#56B4E9")[seq_len(k)]
        }
        names(pal_vals) <- lvl
      }

      y_range <- range(df$..value.., na.rm = TRUE)
      y_span  <- diff(y_range)
      if (y_span == 0) y_span <- 1
      badge_y <- settings$cld_y %||% (y_range[2] + 0.08 * y_span)

      lbl_df <- cld_res$letters
      lbl_df$..group.. <- factor(as.character(lbl_df$group), levels = lvl)
      lbl_df$..badge_y.. <- badge_y

      x_labels <- if (isTRUE(settings$cld_show_n)) {
        stats::setNames(
          sprintf("%s\n(n = %s)", lvl, scales::comma(lbl_df$n[match(lvl, as.character(lbl_df$group))])),
          lvl
        )
      } else {
        stats::setNames(lvl, lvl)
      }

      p <- ggplot2::ggplot(df, ggplot2::aes(x = .data[["..group.."]], y = .data[["..value.."]])) +
        ggplot2::geom_point(
          data = pts_df,
          ggplot2::aes(color = .data[["..group.."]]),
          position = ggplot2::position_jitter(width = settings$cld_jitter_width, seed = settings$cld_seed),
          size = settings$cld_point_size,
          alpha = settings$cld_point_alpha,
          stroke = 0,
          show.legend = FALSE
        ) +
        ggplot2::geom_violin(
          ggplot2::aes(fill = .data[["..group.."]]),
          alpha     = settings$cld_violin_alpha,
          color     = "grey30",
          linewidth = 0.35,
          width     = settings$cld_violin_width,
          trim      = settings$cld_trim,
          show.legend = FALSE
        ) +
        ggplot2::geom_boxplot(
          width         = settings$cld_box_width,
          fill          = "white",
          color         = "grey15",
          outlier.shape = NA,
          linewidth     = 0.45,
          alpha         = 0.95
        )

      if (isTRUE(settings$cld_show_cld)) {
        p <- p + ggplot2::geom_label(
          data = lbl_df,
          ggplot2::aes(
            x = .data[["..group.."]],
            y = .data[["..badge_y.."]],
            label = .data[["letter"]]
          ),
          inherit.aes   = FALSE,
          fontface      = "bold",
          size          = settings$cld_size,
          color         = "grey15",
          fill          = "white",
          label.padding = grid::unit(0.22, "lines"),
          linewidth     = 0.3
        )
      }

      p <- p +
        ggplot2::scale_fill_manual(values = pal_vals, guide = "none") +
        ggplot2::scale_color_manual(values = pal_vals, guide = "none") +
        ggplot2::scale_x_discrete(labels = x_labels) +
        ggplot2::coord_cartesian(ylim = c(y_range[1] - 0.04 * y_span, badge_y + 0.09 * y_span))

      p
    }
  )
}
