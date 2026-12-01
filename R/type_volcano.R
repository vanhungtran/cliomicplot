# ===========================================================================
# cliomicplot: Volcano Plot Type
# For differential expression / omics results visualization
# ===========================================================================

#' Volcano Plot Type
#'
#' @description Creates publication-ready volcano plots for visualizing
#'   differential expression or other omics results. Points are colored by
#'   significance and log2 fold-change thresholds.
#'
#' @param pval_cutoff P-value cutoff for significance (default 0.05)
#' @param fc_cutoff Absolute log2 fold-change cutoff (default 1, i.e. 2-fold)
#' @param point_size Point size (default 2.2)
#' @param point_alpha Point transparency (default 0.72)
#' @param label_genes Character vector of gene names to label, or "significant"
#'   to label all significant genes, or NULL for no labels.
#' @param max_overlaps Maximum overlapping labels for ggrepel (default 25)
#' @param up_color Color for upregulated points (default "red")
#' @param down_color Color for downregulated points (default "blue")
#' @param ns_color Color for non-significant points (default "grey70")
#' @param cutoff_region_alpha Alpha for lightly shaded significant regions.
#' @param show_threshold_labels Add text labels for cutoff lines.
#' @param color_concept Color mapping strategy: \code{"preset"} (default,
#'   resolves journal palette Up/Down colors), \code{"volcano3d"} (uses the
#'   high-contrast \pkg{volcano3D} RGB-CMY scheme with \code{grey60}
#'   non-significant background), or \code{"significance"} (continuous
#'   diverging gradient scaled by signed \eqn{-\log_{10} P}).
#' @param label_top Optional integer. When \code{label_genes = NULL} and
#'   \code{label_top} is set (e.g. \code{label_top = 6}), automatically labels
#'   the top \code{label_top} up-regulated and top \code{label_top}
#'   down-regulated features ranked by \eqn{-\log_{10}(P) \times |\log_2\text{FC}|}.
#' @param show_counts Logical; if \code{TRUE}, annotates the upper-right and
#'   upper-left corners with \code{Up: n} and \code{Down: n} counts (default
#'   \code{FALSE}).
#' @param size_by_sig Logical; if \code{TRUE}, gently scales point size by
#'   \eqn{-\log_{10}(P)} for significant features (default \code{FALSE}).
#' @param force Force of repulsion between labels in ggrepel (default 2).
#' @param seed Random seed for reproducible ggrepel layout (default 42).
#'
#' @return A cliplot_type object for use with \code{\link{cliplot}}.
#'
#' @details
#' Formula orientation matters. cliplot uses the standard \code{y ~ x}
#' convention, and a volcano plot puts log2 fold-change on the x-axis and
#' significance on the y-axis. Supply the formula as
#' \code{-log10(PValue) ~ logFC} (i.e. \code{y ~ x} with the significance
#' term on the left). Row names of \code{data} are used as gene labels.
#' Use an FDR-adjusted p-value column (e.g. \code{padj}) for the y term when
#' available, so the significance threshold reflects multiple-testing control.
#' For three-group comparisons inspired by \pkg{volcano3D} (Goldmann & Lewis,
#' \emph{Cell Reports} 2019), see \code{\link{cli_calc_polar}},
#' \code{\link{type_volcano_polar}}, and \code{\link{cliplot_volcano3d}}.
#'
#' @examples
#' \dontrun{
#' # Basic volcano plot (y ~ x: significance ~ fold-change)
#' cliplot(-log10(padj) ~ logFC, data = deg_results, type = "volcano")
#'
#' # volcano3D color concept with automatic top-gene labels and counts
#' cliplot(-log10(padj) ~ logFC, data = deg_results,
#'         type = type_volcano(color_concept = "volcano3d",
#'                             label_top = 5, show_counts = TRUE))
#'
#' # Custom cutoffs
#' cliplot(-log10(padj) ~ logFC, data = deg_results,
#'         type = type_volcano(pval_cutoff = 0.01, fc_cutoff = 1.5))
#' }
#'
#' @export
type_volcano = function(
    pval_cutoff  = 0.05,
    fc_cutoff    = 1,
    point_size   = 2.2,
    point_alpha  = 0.72,
    label_genes  = NULL,
    max_overlaps = 25,
    up_color     = NULL,
    down_color   = NULL,
    ns_color     = "#A8B0BA",
    cutoff_region_alpha = 0.045,
    show_threshold_labels = TRUE,
    color_concept = c("preset", "volcano3d", "significance"),
    label_top    = NULL,
    show_counts  = FALSE,
    size_by_sig  = FALSE,
    force        = 2,
    seed         = 42
) {
  color_concept <- match.arg(color_concept)
  cliplot_type(
    data = function(settings, ...) {
      # Volcano expects x = log2FC, y = -log10(pvalue)
      # The user provides these via formula: -log10(pval) ~ logFC
      # x = logFC, y = -log10(pval)
      df = settings$data
      if (is.null(df)) {
        # Build from x, y vectors
        df = data.frame(
          logFC    = settings$x,
          negLogP  = settings$y,
          row.names = if (!is.null(names(settings$x))) names(settings$x)
                      else paste0("gene", seq_along(settings$x))
        )
      } else {
        df$logFC   = settings$x
        df$negLogP = settings$y
      }

      # Classify genes
      df$sig = "NS"
      df$sig[df$negLogP > -log10(pval_cutoff) & df$logFC > fc_cutoff]  = "Up"
      df$sig[df$negLogP > -log10(pval_cutoff) & df$logFC < -fc_cutoff] = "Down"

      # Signed significance score for gradient/ranking
      df$signed_sig = sign(df$logFC) * df$negLogP
      df$rank_score = df$negLogP * abs(df$logFC)

      # Label column
      df$label = ""
      gene_ids = if (!is.null(rownames(df))) rownames(df) else as.character(seq_len(nrow(df)))
      if (!is.null(label_genes)) {
        if (identical(label_genes, "significant")) {
          df$label[df$sig != "NS"] = gene_ids[df$sig != "NS"]
        } else {
          df$label[gene_ids %in% label_genes] = gene_ids[gene_ids %in% label_genes]
        }
      } else if (!is.null(label_top) && is.numeric(label_top) && label_top > 0) {
        n_top <- as.integer(label_top)
        up_idx <- which(df$sig == "Up")
        dn_idx <- which(df$sig == "Down")
        if (length(up_idx) > 0) {
          pick_u <- up_idx[order(df$rank_score[up_idx], decreasing = TRUE)][seq_len(min(n_top, length(up_idx)))]
          df$label[pick_u] <- gene_ids[pick_u]
        }
        if (length(dn_idx) > 0) {
          pick_d <- dn_idx[order(df$rank_score[dn_idx], decreasing = TRUE)][seq_len(min(n_top, length(dn_idx)))]
          df$label[pick_d] <- gene_ids[pick_d]
        }
      }

      settings$volcano_data  = df
      settings$pval_cutoff   = pval_cutoff
      settings$fc_cutoff     = fc_cutoff
      settings$point_size    = point_size
      settings$point_alpha   = point_alpha
      settings$max_overlaps  = max_overlaps
      settings$up_color      = up_color
      settings$down_color    = down_color
      settings$ns_color      = ns_color
      settings$cutoff_region_alpha = cutoff_region_alpha
      settings$show_threshold_labels = show_threshold_labels
      settings$color_concept = color_concept
      settings$show_counts   = show_counts
      settings$size_by_sig   = size_by_sig
      settings$ggforce       = force
      settings$ggseed        = seed
    },
    draw = function(data, mapping, settings, ...) {
      df = settings$volcano_data
      if (is.null(df)) return(ggplot2::ggplot())

      pal_nm = settings$palette %||% "nature"
      concept = settings$color_concept %||% "preset"
      if (identical(pal_nm, "volcano3d") && identical(concept, "preset")) {
        concept = "volcano3d"
      }

      # Resolve palette-aware colors if not explicitly overridden
      u_col = settings$up_color
      d_col = settings$down_color
      n_col = settings$ns_color
      if (identical(concept, "volcano3d")) {
        u_col = u_col %||% "#E41A1C"
        d_col = d_col %||% "#1E90FF"
        if (identical(n_col, "#A8B0BA")) n_col = "grey60"
      } else if (is.null(u_col) || is.null(d_col)) {
        if (pal_nm == "science") {
          u_col = u_col %||% "#EE0000"
          d_col = d_col %||% "#3B4992"
        } else if (pal_nm == "lancet") {
          u_col = u_col %||% "#ED0000"
          d_col = d_col %||% "#00468B"
        } else if (pal_nm == "cell") {
          u_col = u_col %||% "#D81B60"
          d_col = d_col %||% "#00B4D8"
        } else if (pal_nm == "nejm") {
          u_col = u_col %||% "#BC3C29"
          d_col = d_col %||% "#0072B5"
        } else if (pal_nm %in% c("scifig", "pathology")) {
          u_col = u_col %||% "#D55E00"
          d_col = d_col %||% "#0072B2"
        } else if (pal_nm == "nature") {
          u_col = u_col %||% "#E64B35"
          d_col = d_col %||% "#4DBBD5"
        } else {
          u_col = u_col %||% "#D73027"
          d_col = d_col %||% "#2B6CB0"
        }
      }

      sig_colors = c(
        "Up"   = u_col,
        "Down" = d_col,
        "NS"   = n_col
      )

      # significance line
      pval_line = -log10(settings$pval_cutoff)

      cutoff_regions = data.frame(
        xmin = c(-Inf, settings$fc_cutoff),
        xmax = c(-settings$fc_cutoff, Inf),
        ymin = pval_line,
        ymax = Inf,
        sig = c("Down", "Up"),
        stringsAsFactors = FALSE
      )

      p = ggplot2::ggplot(df, ggplot2::aes(x = .data[["logFC"]],
                                            y = .data[["negLogP"]])) +
        ggplot2::geom_rect(
          data = cutoff_regions,
          ggplot2::aes(xmin = .data[["xmin"]], xmax = .data[["xmax"]],
                       ymin = .data[["ymin"]], ymax = .data[["ymax"]],
                       fill = .data[["sig"]]),
          inherit.aes = FALSE,
          alpha = settings$cutoff_region_alpha,
          color = NA,
          show.legend = FALSE
        ) +
        ggplot2::scale_fill_manual(values = sig_colors)

      # Plot NS underneath, significant points on top
      df_ns  = df[df$sig == "NS", , drop = FALSE]
      df_sig = df[df$sig != "NS", , drop = FALSE]

      if (identical(concept, "significance")) {
        if (nrow(df_ns) > 0) {
          p = p + ggplot2::geom_point(
            data = df_ns,
            color = n_col,
            size  = settings$point_size * 0.85,
            alpha = settings$point_alpha * 0.65
          )
        }
        if (nrow(df_sig) > 0) {
          max_abs <- max(abs(df_sig$signed_sig), na.rm = TRUE)
          if (!is.finite(max_abs) || max_abs == 0) max_abs <- 1
          if (isTRUE(settings$size_by_sig)) {
            p = p + ggplot2::geom_point(
              data = df_sig,
              ggplot2::aes(color = .data[["signed_sig"]],
                           size  = pmin(.data[["negLogP"]], 30)),
              alpha = min(1, settings$point_alpha + 0.15)
            ) +
              ggplot2::scale_size_continuous(range = c(settings$point_size * 0.85, settings$point_size * 2.0), guide = "none")
          } else {
            p = p + ggplot2::geom_point(
              data = df_sig,
              ggplot2::aes(color = .data[["signed_sig"]]),
              size  = settings$point_size,
              alpha = min(1, settings$point_alpha + 0.15)
            )
          }
          p = p + ggplot2::scale_color_gradientn(
            colors = c("#1E90FF", "#00CED1", "#B0B7C0", "#EEAD0E", "#E41A1C"),
            values = c(0, 0.35, 0.5, 0.65, 1),
            limits = c(-max_abs, max_abs),
            name   = expression(sign(FC) %*% -log[10](P))
          )
        }
      } else {
        if (isTRUE(settings$size_by_sig)) {
          if (nrow(df_ns) > 0) {
            p = p + ggplot2::geom_point(
              data = df_ns,
              ggplot2::aes(color = .data[["sig"]]),
              size  = settings$point_size * 0.8,
              alpha = settings$point_alpha * 0.65
            )
          }
          if (nrow(df_sig) > 0) {
            p = p + ggplot2::geom_point(
              data = df_sig,
              ggplot2::aes(color = .data[["sig"]],
                           size  = pmin(.data[["negLogP"]], 30)),
              alpha = min(1, settings$point_alpha + 0.12)
            ) +
              ggplot2::scale_size_continuous(range = c(settings$point_size * 0.85, settings$point_size * 2.1), guide = "none")
          }
        } else {
          p = p + ggplot2::geom_point(
            ggplot2::aes(color = .data[["sig"]]),
            size  = settings$point_size,
            alpha = settings$point_alpha
          )
        }
        p = p + ggplot2::scale_color_manual(
          values = sig_colors,
          breaks = c("Up", "Down", "NS"),
          name = "",
          guide = ggplot2::guide_legend(override.aes = list(size = 3.6, alpha = 1))
        )
      }

      p = p +
        ggplot2::geom_hline(
          yintercept = pval_line,
          linetype   = "dashed",
          color      = "#4A4F57",
          linewidth  = 0.45
        ) +
        ggplot2::geom_vline(
          xintercept = c(-settings$fc_cutoff, settings$fc_cutoff),
          linetype   = "dashed",
          color      = "#4A4F57",
          linewidth  = 0.45
        ) +
        ggplot2::labs(
          x = expression(log[2]~"Fold Change"),
          y = expression(-log[10]~"(p-value)")
        )

      if (settings$show_threshold_labels) {
        p = p +
          ggplot2::annotate(
            "label",
            x = Inf,
            y = pval_line,
            label = sprintf("p = %.3g", settings$pval_cutoff),
            hjust = 1.05,
            vjust = -0.35,
            size = 3,
            linewidth = 0,
            fill = "white",
            color = "#4A4F57",
            alpha = 0.9
          )
      }

      if (isTRUE(settings$show_counts)) {
        n_up <- sum(df$sig == "Up", na.rm = TRUE)
        n_dn <- sum(df$sig == "Down", na.rm = TRUE)
        p = p +
          ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.03, 0.13))) +
          ggplot2::annotate(
            "label",
            x = Inf, y = Inf,
            label = sprintf("Up: %d", n_up),
            hjust = 1.08, vjust = 1.15,
            size = 3.1, fontface = "bold",
            fill = "white", color = u_col, linewidth = 0.25, alpha = 0.94
          ) +
          ggplot2::annotate(
            "label",
            x = -Inf, y = Inf,
            label = sprintf("Down: %d", n_dn),
            hjust = -0.08, vjust = 1.15,
            size = 3.1, fontface = "bold",
            fill = "white", color = d_col, linewidth = 0.25, alpha = 0.94
          )
      }

      # Add labels if any
      if (any(df$label != "")) {
        p = p + ggrepel::geom_text_repel(
          ggplot2::aes(label = .data[["label"]]),
          size             = 3.2,
          max.overlaps     = settings$max_overlaps,
          show.legend      = FALSE,
          fontface         = "italic",
          box.padding      = 0.5,
          point.padding    = 0.3,
          force            = settings$ggforce,
          force_pull       = 0.5,
          min.segment.length = 0.1,
          segment.color    = "grey55",
          seed             = settings$ggseed,
          max.time         = 3,
          max.iter         = 50000
        )
      }

      p
    },
    name = "volcano"
  )
}
