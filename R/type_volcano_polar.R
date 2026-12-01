# ===========================================================================
# cliomicplot: Three-Way Polar & 3D Volcano Plots (volcano3D Methodology)
# Inspired by Goldmann & Lewis (volcano3D, Cell Reports 2019)
# ===========================================================================

# Canonical volcano3D 7-color scheme:
#   NS, A+, A+B+, B+, B+C+, C+, A+C+
.volcano3d_default_scheme <- function() {
  c("grey60", "#E41A1C", "#EEAD0E", "#00CD00", "#00CED1", "#1E90FF", "#9B30FF")
}

.extract_deg_cols <- function(df) {
  nms <- colnames(df)
  fc_col <- intersect(c("log2FC", "logFC", "log2FoldChange", "lfc", "estimate"), nms)[1]
  p_col  <- intersect(c("padj", "FDR", "adj.P.Val", "qvalue", "pvalue", "PValue", "P.Value", "pval"), nms)[1]
  if (is.na(fc_col) || is.na(p_col)) {
    stop("Each contrast table must contain a fold-change column (e.g. 'log2FC' or 'logFC') ",
         "and a p-value column (e.g. 'padj' or 'pvalue').", call. = FALSE)
  }
  genes <- if (!is.null(df$gene)) as.character(df$gene)
           else if (!is.null(df$Gene)) as.character(df$Gene)
           else rownames(df)
  if (is.null(genes)) genes <- paste0("Feature_", seq_len(nrow(df)))
  out <- data.frame(
    gene = genes,
    fc   = as.numeric(df[[fc_col]]),
    p    = as.numeric(df[[p_col]]),
    stringsAsFactors = FALSE
  )
  out <- out[!duplicated(out$gene) & is.finite(out$fc) & is.finite(out$p), , drop = FALSE]
  out
}

#' Compute Three-Way Polar Coordinates for 3D / Radial Volcano Plots
#'
#' @description Maps three-class differential expression or omics profiles onto
#'   two-dimensional polar coordinates \eqn{(x, y)} plus an omnibus significance
#'   axis \eqn{z = -\log_{10}(P)}, assigning each feature to one of seven
#'   \pkg{volcano3D} sectors (\code{NS}, three single-group axes \code{A+},
#'   \code{B+}, \code{C+}, and three dual-group overlap sectors \code{A+B+},
#'   \code{B+C+}, \code{A+C+}) with the canonical RGB-CMY + \code{grey60}
#'   color concept.
#'
#' @param data Numeric matrix or data.frame of normalized expression/abundance
#'   values (samples as rows, features as columns; transposed automatically if
#'   \code{ncol(data) == length(outcome)} and \code{nrow(data) != length(outcome)}).
#'   Required unless \code{contrasts} is provided.
#' @param outcome Factor or character vector of length equal to the number of
#'   samples with exactly 3 class levels. Required when \code{data} is used.
#' @param contrasts Optional named list of 2 or 3 pairwise DEG data.frames
#'   (each with \code{log2FC}/\code{logFC} and \code{padj}/\code{pvalue} and
#'   gene rownames or a \code{gene} column) sharing a baseline group, e.g.
#'   \code{list("AD" = series$ad_vs_hc, "PSO" = series$pso_vs_hc)} with
#'   \code{baseline = "Healthy"}. Convenient when starting from pre-computed
#'   differential expression tables rather than sample-level matrices.
#' @param baseline Character label for the shared reference class when
#'   \code{contrasts} has 2 elements (default \code{"Control"}).
#' @param pcutoff Adjusted p-value threshold for sector classification (default
#'   \code{0.05}).
#' @param fc_cutoff Effect-size cutoff (minimum radial z-score or
#'   \eqn{|\log_2\text{FC}|}) required to leave the \code{NS} core (default
#'   \code{0.5}).
#' @param method Group-level statistical test when \code{data} and
#'   \code{outcome} are supplied: \code{"anova"} (default) or \code{"kruskal"}.
#' @param scheme Character vector of 7 colors corresponding to \code{NS},
#'   \code{A+}, \code{A+B+}, \code{B+}, \code{B+C+}, \code{C+}, \code{A+C+}.
#'   Defaults to the \pkg{volcano3D} RGB-CMY + grey60 scheme:
#'   \code{c("grey60", "#E41A1C", "#EEAD0E", "#00CD00", "#00CED1", "#1E90FF", "#9B30FF")}.
#' @param labs Optional character vector of 3 short labels for the 3 classes.
#'
#' @return An object of class \code{"cli_polar"} containing:
#'   \describe{
#'     \item{df}{Data frame with \code{gene}, \code{x}, \code{y}, \code{r},
#'       \code{angle}, \code{negLogP}, \code{padj}, \code{sector}, and
#'       per-group mean/z-score columns.}
#'     \item{levels}{Character vector of the 3 class names.}
#'     \item{sector_levels}{Ordered character vector of the 7 sector names.}
#'     \item{scheme}{Named character vector of the 7 sector colors.}
#'     \item{axes_df}{Data frame of the 3 primary axis spoke endpoints.}
#'   }
#'
#' @references
#' Goldmann K, Lewis MJ (2020). \emph{volcano3D: 3D Volcano Plots and Polar
#' Plots for Three-Class Data}. Lewis MJ et al., \emph{Cell Reports} 28(9):2455-2470 (2019).
#'
#' @examples
#' \dontrun{
#' # From 2 DEG contrasts against a shared baseline (e.g. Healthy Control)
#' pol <- cli_calc_polar(
#'   contrasts = list("AD" = series$ad_vs_hc, "Psoriasis" = series$pso_vs_hc),
#'   baseline  = "Healthy",
#'   pcutoff   = 0.01,
#'   fc_cutoff = 1.0
#' )
#' cliplot(data = pol, type = type_volcano_polar(label_top = 3))
#' }
#'
#' @export
cli_calc_polar <- function(
    data      = NULL,
    outcome   = NULL,
    contrasts = NULL,
    baseline  = "Control",
    pcutoff   = 0.05,
    fc_cutoff = 0.5,
    method    = c("anova", "kruskal"),
    scheme    = NULL,
    labs      = NULL
) {
  method <- match.arg(method)
  cols7 <- scheme %||% .volcano3d_default_scheme()
  if (length(cols7) != 7L) {
    stop("`scheme` must have length 7: (NS, A+, A+B+, B+, B+C+, C+, A+C+).", call. = FALSE)
  }

  # Angles for 3 classes: top (90 deg), bottom-left (210 deg), bottom-right (330 deg)
  angles_deg <- c(90, 210, 330)
  angles_rad <- angles_deg * pi / 180

  if (!is.null(contrasts)) {
    if (!is.list(contrasts) || length(contrasts) < 2L) {
      stop("`contrasts` must be a named list of 2 or 3 DEG data.frames.", call. = FALSE)
    }
    cnms <- names(contrasts) %||% paste0("Group", seq_along(contrasts))
    d1 <- .extract_deg_cols(contrasts[[1]])
    d2 <- .extract_deg_cols(contrasts[[2]])
    common <- intersect(d1$gene, d2$gene)
    if (length(common) < 3L) {
      stop("Need at least 3 overlapping features across contrasts.", call. = FALSE)
    }
    d1 <- d1[match(common, d1$gene), , drop = FALSE]
    d2 <- d2[match(common, d2$gene), , drop = FALSE]

    # Relative expression across 3 groups: A, B, and C (baseline)
    lvl_names <- if (!is.null(labs) && length(labs) == 3L) labs else c(cnms[1], cnms[2], baseline)
    mA <- d1$fc
    mB <- d2$fc
    mC <- rep(0, length(common))

    pA <- pmax(d1$p, 1e-300)
    pB <- pmax(d2$p, 1e-300)
    # Combined omnibus significance via Fisher's method across the two contrasts
    chi_stat <- -2 * (log(pA) + log(pB))
    p_omni <- stats::pchisq(chi_stat, df = 4, lower.tail = FALSE)
    padj_omni <- stats::p.adjust(p_omni, method = "BH")
    negLogP <- pmin(-log10(pmax(padj_omni, 1e-300)), 100)

    # Center each gene's 3-group profile so the vector resultant reflects relative direction
    mat3 <- cbind(mA, mB, mC)
    row_mu <- rowMeans(mat3)
    zA <- mA - row_mu
    zB <- mB - row_mu
    zC <- mC - row_mu

    x <- zA * cos(angles_rad[1]) + zB * cos(angles_rad[2]) + zC * cos(angles_rad[3])
    y <- zA * sin(angles_rad[1]) + zB * sin(angles_rad[2]) + zC * sin(angles_rad[3])
    r <- sqrt(x^2 + y^2)

    # Significance flags per group relative to baseline / each other
    sigA <- (d1$p < pcutoff) & (d1$fc > fc_cutoff)
    sigB <- (d2$p < pcutoff) & (d2$fc > fc_cutoff)
    sigC <- ((d1$p < pcutoff & d1$fc < -fc_cutoff) | (d2$p < pcutoff & d2$fc < -fc_cutoff)) &
            (mA <= 0 & mB <= 0)
    is_sig <- (padj_omni < pcutoff) & (r > fc_cutoff * 0.5)

    sec <- rep("NS", length(common))
    for (i in seq_along(common)) {
      if (!is_sig[i]) next
      a_on <- isTRUE(sigA[i]) || (zA[i] > 0 && zA[i] >= max(zB[i], zC[i]) * 0.45)
      b_on <- isTRUE(sigB[i]) || (zB[i] > 0 && zB[i] >= max(zA[i], zC[i]) * 0.45)
      c_on <- isTRUE(sigC[i]) || (zC[i] > 0 && zC[i] >= max(zA[i], zB[i]) * 0.45)

      if (a_on && b_on && !c_on) {
        sec[i] <- paste0(lvl_names[1], "+", lvl_names[2], "+")
      } else if (b_on && c_on && !a_on) {
        sec[i] <- paste0(lvl_names[2], "+", lvl_names[3], "+")
      } else if (a_on && c_on && !b_on) {
        sec[i] <- paste0(lvl_names[1], "+", lvl_names[3], "+")
      } else {
        # Dominant single axis by angle
        idx_max <- which.max(c(zA[i], zB[i], zC[i]))
        sec[i] <- paste0(lvl_names[idx_max], "+")
      }
    }

    df <- data.frame(
      gene    = common,
      x       = x,
      y       = y,
      r       = r,
      angle   = (atan2(y, x) * 180 / pi) %% 360,
      negLogP = negLogP,
      padj    = padj_omni,
      mean_A  = mA,
      mean_B  = mB,
      mean_C  = mC,
      sector  = sec,
      stringsAsFactors = FALSE
    )
  } else {
    if (is.null(data) || is.null(outcome)) {
      stop("Provide either `data` + `outcome` or `contrasts`.", call. = FALSE)
    }
    outcome <- as.factor(outcome)
    if (nlevels(outcome) != 3L) {
      stop("`outcome` must have exactly 3 levels for a 3-way polar volcano plot.", call. = FALSE)
    }
    mat <- as.matrix(data)
    if (ncol(mat) == length(outcome) && nrow(mat) != length(outcome)) {
      mat <- t(mat)
    }
    if (nrow(mat) != length(outcome)) {
      stop("Number of sample rows in `data` must match length of `outcome`.", call. = FALSE)
    }

    raw_lvls <- levels(outcome)
    lvl_names <- if (!is.null(labs) && length(labs) == 3L) labs else raw_lvls

    idxA <- which(outcome == raw_lvls[1])
    idxB <- which(outcome == raw_lvls[2])
    idxC <- which(outcome == raw_lvls[3])

    n_feat <- ncol(mat)
    feat_names <- colnames(mat) %||% paste0("Feature_", seq_len(n_feat))

    mA <- colMeans(mat[idxA, , drop = FALSE], na.rm = TRUE)
    mB <- colMeans(mat[idxB, , drop = FALSE], na.rm = TRUE)
    mC <- colMeans(mat[idxC, , drop = FALSE], na.rm = TRUE)

    p_omni <- numeric(n_feat)
    for (j in seq_len(n_feat)) {
      v <- mat[, j]
      p_omni[j] <- tryCatch({
        if (method == "anova") {
          stats::oneway.test(v ~ outcome, var.equal = TRUE)$p.value
        } else {
          stats::kruskal.test(v ~ outcome)$p.value
        }
      }, error = function(e) 1)
    }
    p_omni[!is.finite(p_omni)] <- 1
    padj_omni <- stats::p.adjust(p_omni, method = "BH")
    negLogP <- pmin(-log10(pmax(padj_omni, 1e-300)), 100)

    # Row-wise z-scores across the 3 group means
    mat3 <- cbind(mA, mB, mC)
    row_mu <- rowMeans(mat3)
    row_sd <- apply(mat3, 1, stats::sd)
    row_sd[!is.finite(row_sd) | row_sd == 0] <- 1
    zA <- (mA - row_mu) / row_sd
    zB <- (mB - row_mu) / row_sd
    zC <- (mC - row_mu) / row_sd

    x <- zA * cos(angles_rad[1]) + zB * cos(angles_rad[2]) + zC * cos(angles_rad[3])
    y <- zA * sin(angles_rad[1]) + zB * sin(angles_rad[2]) + zC * sin(angles_rad[3])
    r <- sqrt(x^2 + y^2)

    is_sig <- (padj_omni < pcutoff) & (r >= fc_cutoff)
    ang <- (atan2(y, x) * 180 / pi) %% 360

    # Assign 6 angular 60-deg sectors around 90, 150, 210, 270, 330, 30
    sec <- rep("NS", n_feat)
    for (i in seq_len(n_feat)) {
      if (!is_sig[i]) next
      a <- ang[i]
      if (a >= 60 && a < 120) {
        sec[i] <- paste0(lvl_names[1], "+")
      } else if (a >= 120 && a < 180) {
        sec[i] <- paste0(lvl_names[1], "+", lvl_names[2], "+")
      } else if (a >= 180 && a < 240) {
        sec[i] <- paste0(lvl_names[2], "+")
      } else if (a >= 240 && a < 300) {
        sec[i] <- paste0(lvl_names[2], "+", lvl_names[3], "+")
      } else if (a >= 300 && a < 360) {
        sec[i] <- paste0(lvl_names[3], "+")
      } else {
        sec[i] <- paste0(lvl_names[1], "+", lvl_names[3], "+")
      }
    }

    df <- data.frame(
      gene    = feat_names,
      x       = x,
      y       = y,
      r       = r,
      angle   = ang,
      negLogP = negLogP,
      padj    = padj_omni,
      mean_A  = mA,
      mean_B  = mB,
      mean_C  = mC,
      sector  = sec,
      stringsAsFactors = FALSE
    )
  }

  sector_levels <- c(
    "NS",
    paste0(lvl_names[1], "+"),
    paste0(lvl_names[1], "+", lvl_names[2], "+"),
    paste0(lvl_names[2], "+"),
    paste0(lvl_names[2], "+", lvl_names[3], "+"),
    paste0(lvl_names[3], "+"),
    paste0(lvl_names[1], "+", lvl_names[3], "+")
  )
  df$sector <- factor(df$sector, levels = sector_levels)
  named_scheme <- stats::setNames(cols7, sector_levels)

  max_r <- max(df$r, na.rm = TRUE) * 1.12
  if (!is.finite(max_r) || max_r == 0) max_r <- 1
  axes_df <- data.frame(
    group = lvl_names,
    xend  = max_r * cos(angles_rad),
    yend  = max_r * sin(angles_rad),
    xlab  = max_r * 1.12 * cos(angles_rad),
    ylab  = max_r * 1.12 * sin(angles_rad),
    stringsAsFactors = FALSE
  )

  structure(
    list(
      df            = df,
      levels        = lvl_names,
      sector_levels = sector_levels,
      scheme        = named_scheme,
      axes_df       = axes_df,
      pcutoff       = pcutoff,
      fc_cutoff     = fc_cutoff
    ),
    class = "cli_polar"
  )
}

#' Three-Way Polar Volcano Plot Type
#'
#' @description Renders a 2D three-way radial polar volcano plot following the
#'   \pkg{volcano3D} methodology (Goldmann & Lewis, \emph{Cell Reports} 2019).
#'   Features are positioned in polar coordinates according to their relative
#'   enrichment across three biological classes and colored using the 7-sector
#'   RGB-CMY + \code{grey60} scheme.
#'
#' @param point_size Base point size (default \code{2.0}).
#' @param point_alpha Point transparency for significant features (default
#'   \code{0.82}).
#' @param size_by_sig Logical; scale significant point sizes by
#'   \eqn{-\log_{10}(P)} (default \code{TRUE}).
#' @param scheme Optional named or length-7 color vector overriding the
#'   \pkg{volcano3D} palette.
#' @param label_genes Optional character vector of specific gene names to label.
#' @param label_top Integer; automatically label the top \code{label_top}
#'   features per active sector ranked by \code{r * negLogP} (default \code{2}).
#'   Set to \code{0} or \code{NULL} to suppress automatic labels.
#' @param max_overlaps Maximum label overlaps in \code{ggrepel} (default \code{25}).
#' @param show_axis_labels Logical; draw the three group axis titles at the tips
#'   of the radial spokes (default \code{TRUE}).
#' @param axis_color Color of radial spokes and concentric grid rings (default
#'   \code{"#6B7280"}).
#' @param force Repulsion force in \code{ggrepel} (default \code{2.5}).
#' @param seed Random seed for \code{ggrepel} (default \code{42}).
#'
#' @return A \code{cliplot_type} object for use with \code{\link{cliplot}}.
#'
#' @export
type_volcano_polar <- function(
    point_size       = 2.0,
    point_alpha      = 0.82,
    size_by_sig      = TRUE,
    scheme           = NULL,
    label_genes      = NULL,
    label_top        = 2,
    max_overlaps     = 25,
    show_axis_labels = TRUE,
    axis_color       = "#6B7280",
    force            = 2.5,
    seed             = 42
) {
  cliplot_type(
    data = function(settings, ...) {
      d <- settings$data
      if (inherits(d, "cli_polar")) {
        settings$polar_obj <- d
      } else if (is.data.frame(d) && all(c("x", "y", "sector") %in% names(d))) {
        lvl <- levels(factor(d$sector))
        sch <- scheme %||% .volcano3d_default_scheme()[seq_along(lvl)]
        settings$polar_obj <- list(
          df = d,
          sector_levels = lvl,
          scheme = stats::setNames(sch, lvl),
          axes_df = NULL
        )
      } else {
        stop("`type_volcano_polar()` requires a `cli_polar` object from `cli_calc_polar()`.", call. = FALSE)
      }
      settings$vp_point_size  <- point_size
      settings$vp_point_alpha <- point_alpha
      settings$vp_size_by_sig <- size_by_sig
      settings$vp_scheme      <- scheme
      settings$vp_label_genes <- label_genes
      settings$vp_label_top   <- label_top
      settings$vp_max_overlaps <- max_overlaps
      settings$vp_show_axes   <- show_axis_labels
      settings$vp_axis_color  <- axis_color
      settings$vp_force       <- force
      settings$vp_seed        <- seed
    },
    draw = function(data, mapping, settings, ...) {
      pol <- settings$polar_obj
      df <- pol$df
      pal <- settings$vp_scheme %||% pol$scheme
      if (is.null(names(pal)) && !is.null(pol$sector_levels)) {
        pal <- stats::setNames(pal, pol$sector_levels)
      }

      # Select labels
      df$label <- ""
      if (!is.null(settings$vp_label_genes)) {
        df$label[df$gene %in% settings$vp_label_genes] <- df$gene[df$gene %in% settings$vp_label_genes]
      } else if (!is.null(settings$vp_label_top) && settings$vp_label_top > 0) {
        n_top <- as.integer(settings$vp_label_top)
        score <- df$r * (df$negLogP + 0.5)
        for (sec_lv in setdiff(levels(factor(df$sector)), "NS")) {
          idx <- which(as.character(df$sector) == sec_lv)
          if (length(idx) > 0) {
            pick <- idx[order(score[idx], decreasing = TRUE)][seq_len(min(n_top, length(idx)))]
            df$label[pick] <- df$gene[pick]
          }
        }
      }

      max_r <- max(df$r, na.rm = TRUE) * 1.12
      if (!is.finite(max_r) || max_r == 0) max_r <- 1
      ring_vals <- pretty(c(0, max_r), n = 3)
      ring_vals <- ring_vals[ring_vals > 0 & ring_vals <= max_r * 1.05]
      if (length(ring_vals) == 0) ring_vals <- max_r * c(0.4, 0.8)

      theta_seq <- seq(0, 2 * pi, length.out = 180)
      rings_df <- do.call(rbind, lapply(ring_vals, function(rv) {
        data.frame(r = rv, gx = rv * cos(theta_seq), gy = rv * sin(theta_seq))
      }))

      # Legend counts
      sec_tab <- table(factor(df$sector, levels = names(pal)))
      sec_labs <- stats::setNames(
        sprintf("%s (%d)", names(sec_tab), as.integer(sec_tab)),
        names(sec_tab)
      )

      p <- ggplot2::ggplot() +
        ggplot2::geom_path(
          data = rings_df,
          ggplot2::aes(x = .data[["gx"]], y = .data[["gy"]], group = .data[["r"]]),
          color = settings$vp_axis_color, linetype = "dashed", linewidth = 0.35, alpha = 0.55
        )

      if (!is.null(pol$axes_df)) {
        p <- p +
          ggplot2::geom_segment(
            data = pol$axes_df,
            ggplot2::aes(x = 0, y = 0, xend = .data[["xend"]], yend = .data[["yend"]]),
            color = settings$vp_axis_color, linewidth = 0.5, alpha = 0.7
          )
      }

      df_ns  <- df[as.character(df$sector) == "NS", , drop = FALSE]
      df_sig <- df[as.character(df$sector) != "NS", , drop = FALSE]

      if (nrow(df_ns) > 0) {
        p <- p + ggplot2::geom_point(
          data = df_ns,
          ggplot2::aes(x = .data[["x"]], y = .data[["y"]], color = .data[["sector"]]),
          size = settings$vp_point_size * 0.78, alpha = 0.50
        )
      }

      if (nrow(df_sig) > 0) {
        if (isTRUE(settings$vp_size_by_sig)) {
          p <- p + ggplot2::geom_point(
            data = df_sig,
            ggplot2::aes(x = .data[["x"]], y = .data[["y"]],
                         color = .data[["sector"]],
                         size  = pmin(.data[["negLogP"]], 30)),
            alpha = settings$vp_point_alpha
          ) +
            ggplot2::scale_size_continuous(
              range = c(settings$vp_point_size * 0.85, settings$vp_point_size * 2.1),
              guide = "none"
            )
        } else {
          p <- p + ggplot2::geom_point(
            data = df_sig,
            ggplot2::aes(x = .data[["x"]], y = .data[["y"]], color = .data[["sector"]]),
            size = settings$vp_point_size, alpha = settings$vp_point_alpha
          )
        }
      }

      if (isTRUE(settings$vp_show_axes) && !is.null(pol$axes_df)) {
        p <- p + ggplot2::geom_text(
          data = pol$axes_df,
          ggplot2::aes(x = .data[["xlab"]], y = .data[["ylab"]], label = .data[["group"]]),
          fontface = "bold", size = 3.6, color = "#1F2937"
        )
      }

      if (any(df$label != "")) {
        p <- p + ggrepel::geom_text_repel(
          data = df[df$label != "", , drop = FALSE],
          ggplot2::aes(x = .data[["x"]], y = .data[["y"]],
                       label = .data[["label"]], color = .data[["sector"]]),
          size = 3.0, fontface = "italic",
          max.overlaps = settings$vp_max_overlaps,
          box.padding = 0.4, point.padding = 0.25,
          force = settings$vp_force, seed = settings$vp_seed,
          segment.color = "grey55", show.legend = FALSE
        )
      }

      lim <- max_r * 1.24
      p +
        ggplot2::scale_color_manual(
          values = pal,
          breaks = names(pal),
          labels = sec_labs,
          name   = "Polar Sector",
          drop   = FALSE,
          guide  = ggplot2::guide_legend(override.aes = list(size = 3.5, alpha = 1))
        ) +
        ggplot2::coord_fixed(xlim = c(-lim, lim), ylim = c(-lim, lim), clip = "off") +
        ggplot2::labs(x = NULL, y = NULL) +
        ggplot2::theme(
          axis.text  = ggplot2::element_blank(),
          axis.ticks = ggplot2::element_blank(),
          axis.line  = ggplot2::element_blank(),
          panel.grid = ggplot2::element_blank()
        )
    },
    name = "volcano_polar"
  )
}

#' 3D Cylindrical Volcano Plot (Interactive Plotly or Static Perspective)
#'
#' @description Projects three-way polar coordinates \eqn{(x, y)} and omnibus
#'   significance \eqn{z = -\log_{10}(P)} into a three-dimensional cylindrical
#'   volcano plot following \pkg{volcano3D}. Supports both interactive
#'   \pkg{plotly} HTML widgets (\code{interactive = TRUE}) and static 2.5D
#'   perspective \pkg{ggplot2} figures (\code{interactive = FALSE}) for
#'   manuscripts and Quarto books.
#'
#' @param polar_obj A \code{"cli_polar"} object from \code{\link{cli_calc_polar}}.
#' @param interactive Logical; if \code{TRUE} (default) and \pkg{plotly} is
#'   installed, returns an interactive 3D \code{plotly} object. If \code{FALSE}
#'   (or if \pkg{plotly} is unavailable), returns a static \code{ggplot2} 2.5D
#'   cylindrical projection.
#' @param point_size Point size (default \code{3.0} for plotly, \code{1.8} for
#'   static ggplot).
#' @param z_cap Maximum \eqn{-\log_{10}(P)} cap to keep extreme p-values from
#'   compressing the cylinder height (default \code{45}).
#' @param label_top Number of top features per active sector to label with
#'   vertical drop stems in static mode (default \code{2}).
#' @param title Optional plot title.
#' @param preset Journal theme preset used in static mode (default
#'   \code{"nature"}).
#'
#' @return A \code{plotly} widget or \code{ggplot} object.
#'
#' @export
cliplot_volcano3d <- function(
    polar_obj,
    interactive = TRUE,
    point_size  = NULL,
    z_cap       = 45,
    label_top   = 2,
    title       = NULL,
    preset      = "nature"
) {
  if (!inherits(polar_obj, "cli_polar")) {
    stop("`polar_obj` must be a `cli_polar` object from `cli_calc_polar()`.", call. = FALSE)
  }
  df <- polar_obj$df
  df$z_val <- pmin(df$negLogP, z_cap)
  pal <- polar_obj$scheme

  if (isTRUE(interactive) && requireNamespace("plotly", quietly = TRUE)) {
    psz <- point_size %||% 3.2
    df$hover <- sprintf(
      "<b>%s</b><br>Sector: %s<br>r: %.2f<br>-log10(P): %.2f",
      df$gene, as.character(df$sector), df$r, df$negLogP
    )
    p3 <- plotly::plot_ly(
      data = df,
      x = ~x, y = ~y, z = ~z_val,
      color = ~sector, colors = unname(pal),
      type = "scatter3d", mode = "markers",
      text = ~hover, hoverinfo = "text",
      marker = list(size = psz, opacity = 0.85)
    )
    # Add 3 radial axis spokes on z = 0 plane
    if (!is.null(polar_obj$axes_df)) {
      for (k in seq_len(nrow(polar_obj$axes_df))) {
        ax <- polar_obj$axes_df[k, ]
        p3 <- plotly::add_trace(
          p3,
          x = c(0, ax$xend), y = c(0, ax$yend), z = c(0, 0),
          type = "scatter3d", mode = "lines+text",
          text = c("", ax$group), textposition = "top center",
          line = list(color = "#4A4F57", width = 3),
          showlegend = FALSE, inherit = FALSE
        )
      }
    }
    return(
      plotly::layout(
        p3,
        title = title %||% "3D Cylindrical Volcano Plot",
        scene = list(
          xaxis = list(title = "Polar X"),
          yaxis = list(title = "Polar Y"),
          zaxis = list(title = "-log10(P)")
        )
      )
    )
  }

  # Static 2.5D perspective projection in ggplot2
  psz <- point_size %||% 1.8
  max_r <- max(df$r, na.rm = TRUE) * 1.12
  if (!is.finite(max_r) || max_r == 0) max_r <- 1
  max_z <- max(df$z_val, na.rm = TRUE)
  if (!is.finite(max_z) || max_z == 0) max_z <- 1

  # Isometric-like projection: tilt base ellipse (0.36) and lift z vertically
  proj <- function(x, y, z) {
    px <- x + 0.42 * y
    py <- 0.36 * y + (z / max_z) * (max_r * 1.35)
    list(px = px, py = py)
  }

  pt_proj <- proj(df$x, df$y, df$z_val)
  base_proj <- proj(df$x, df$y, 0)
  df$px <- pt_proj$px
  df$py <- pt_proj$py
  df$bx <- base_proj$px
  df$by <- base_proj$py

  # Base radial rings
  theta_seq <- seq(0, 2 * pi, length.out = 180)
  rings_df <- do.call(rbind, lapply(max_r * c(0.45, 0.90), function(rv) {
    pr <- proj(rv * cos(theta_seq), rv * sin(theta_seq), 0)
    data.frame(r = rv, px = pr$px, py = pr$py)
  }))

  ax_df <- NULL
  if (!is.null(polar_obj$axes_df)) {
    p_end <- proj(polar_obj$axes_df$xend, polar_obj$axes_df$yend, 0)
    p_lab <- proj(polar_obj$axes_df$xlab, polar_obj$axes_df$ylab, 0)
    p_org <- proj(0, 0, 0)
    ax_df <- data.frame(
      group = polar_obj$axes_df$group,
      x0 = p_org$px, y0 = p_org$py,
      x1 = p_end$px, y1 = p_end$py,
      lx = p_lab$px, ly = p_lab$py,
      stringsAsFactors = FALSE
    )
  }

  # Top labels with vertical drop stems
  df$label <- ""
  if (!is.null(label_top) && label_top > 0) {
    n_top <- as.integer(label_top)
    score <- df$r * (df$z_val + 0.5)
    for (sec_lv in setdiff(levels(factor(df$sector)), "NS")) {
      idx <- which(as.character(df$sector) == sec_lv)
      if (length(idx) > 0) {
        pick <- idx[order(score[idx], decreasing = TRUE)][seq_len(min(n_top, length(idx)))]
        df$label[pick] <- df$gene[pick]
      }
    }
  }

  df_ns  <- df[as.character(df$sector) == "NS", , drop = FALSE]
  df_sig <- df[as.character(df$sector) != "NS", , drop = FALSE]
  df_lbl <- df[df$label != "", , drop = FALSE]

  p <- ggplot2::ggplot() +
    ggplot2::geom_path(
      data = rings_df,
      ggplot2::aes(x = .data[["px"]], y = .data[["py"]], group = .data[["r"]]),
      color = "#6B7280", linetype = "dashed", linewidth = 0.35, alpha = 0.6
    )

  if (!is.null(ax_df)) {
    p <- p +
      ggplot2::geom_segment(
        data = ax_df,
        ggplot2::aes(x = .data[["x0"]], y = .data[["y0"]],
                     xend = .data[["x1"]], yend = .data[["y1"]]),
        color = "#4A4F57", linewidth = 0.55
      ) +
      ggplot2::geom_text(
        data = ax_df,
        ggplot2::aes(x = .data[["lx"]], y = .data[["ly"]], label = .data[["group"]]),
        fontface = "bold", size = 3.4, color = "#1F2937"
      )
  }

  if (nrow(df_lbl) > 0) {
    p <- p + ggplot2::geom_segment(
      data = df_lbl,
      ggplot2::aes(x = .data[["bx"]], y = .data[["by"]],
                   xend = .data[["px"]], yend = .data[["py"]],
                   color = .data[["sector"]]),
      linetype = "dotted", linewidth = 0.45, alpha = 0.75, show.legend = FALSE
    )
  }

  if (nrow(df_ns) > 0) {
    p <- p + ggplot2::geom_point(
      data = df_ns,
      ggplot2::aes(x = .data[["px"]], y = .data[["py"]], color = .data[["sector"]]),
      size = psz * 0.75, alpha = 0.45
    )
  }

  if (nrow(df_sig) > 0) {
    p <- p + ggplot2::geom_point(
      data = df_sig,
      ggplot2::aes(x = .data[["px"]], y = .data[["py"]], color = .data[["sector"]]),
      size = psz, alpha = 0.85
    )
  }

  if (nrow(df_lbl) > 0) {
    p <- p + ggrepel::geom_text_repel(
      data = df_lbl,
      ggplot2::aes(x = .data[["px"]], y = .data[["py"]],
                   label = .data[["label"]], color = .data[["sector"]]),
      size = 3.0, fontface = "italic", max.overlaps = 25,
      box.padding = 0.35, segment.color = "grey55", show.legend = FALSE
    )
  }

  sec_tab <- table(factor(df$sector, levels = names(pal)))
  sec_labs <- stats::setNames(
    sprintf("%s (%d)", names(sec_tab), as.integer(sec_tab)),
    names(sec_tab)
  )

  p +
    ggplot2::scale_color_manual(
      values = pal, breaks = names(pal), labels = sec_labs,
      name = "Polar Sector", drop = FALSE,
      guide = ggplot2::guide_legend(override.aes = list(size = 3.4, alpha = 1))
    ) +
    clitheme(preset) +
    ggplot2::labs(title = title, x = NULL, y = NULL) +
    ggplot2::theme(
      axis.text  = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      axis.line  = ggplot2::element_blank(),
      panel.grid = ggplot2::element_blank()
    )
}
