# ===========================================================================
# cliomicplot: PCA Loading Biplot Type
# Visualizes feature/metric redundancy via principal component loading vectors
# with origin crosshairs, category coloring, and haloed repelled labels.
# ===========================================================================

#' PCA Loading Biplot Plot Type
#'
#' @description
#' Creates a publication-ready PCA loading biplot showing variable vectors
#' radiating from the origin \code{(0, 0)} in principal component space.
#' Designed to reveal feature redundancy and dimensional collapse across
#' multi-metric omics or microbiome panels (e.g., 18 alpha diversity metrics
#' collapsing onto ~3 principal axes).
#'
#' @param pc_x Integer principal component for the x-axis (default 1).
#' @param pc_y Integer principal component for the y-axis (default 2).
#' @param center Logical. Center columns prior to PCA (default \code{TRUE}).
#' @param scale. Logical. Scale columns to unit variance prior to PCA (default \code{TRUE}).
#' @param feature_groups Optional named character vector or factor mapping column
#'   names to categories (e.g., \code{c(shannon_entropy = "Information", ...)}).
#'   Alternatively, a character vector aligned with the numeric columns of \code{data}.
#' @param feature_labels Optional named character vector mapping column names to
#'   clean display labels (e.g., \code{c(shannon_entropy = "Shannon", ...)}).
#' @param group_colors Optional named color vector for \code{feature_groups}.
#'   If \code{NULL}, resolves from the active \code{cliplot()} palette (default Okabe-Ito).
#' @param arrow_width Numeric line width for loading arrows (default 0.6).
#' @param arrow_length Numeric arrow head length in cm (default 0.18).
#' @param label_size Numeric font size for repelled feature labels (default 3.0).
#' @param label_halo Logical. If \code{TRUE} (default), adds a white background halo
#'   behind repelled text labels for legibility over crossing arrows.
#' @param crosshair_color Color for dashed origin crosshairs (default \code{"grey75"}).
#' @param legend_title Legend title for feature categories (default \code{"Category"}).
#' @param show_variance_subtitle Logical. If \code{TRUE} (default) and no custom
#'   subtitle is supplied, annotates cumulative variance explained by \code{pc_x} and \code{pc_y}.
#' @param seed Integer random seed for deterministic label repulsion (default 42).
#'
#' @return A \code{cliplot_type} object for use with \code{\link{cliplot}}.
#'
#' @export
#' @examples
#' \dontrun{
#' # Compute PCA loading biplot directly from numeric feature matrix
#' cliplot(iris[, 1:4], type = type_pca_biplot(),
#'         title = "PCA Loading Biplot: Iris Morphology")
#' }
type_pca_biplot = function(
    pc_x                   = 1L,
    pc_y                   = 2L,
    center                 = TRUE,
    scale.                 = TRUE,
    feature_groups         = NULL,
    feature_labels         = NULL,
    group_colors           = NULL,
    arrow_width            = 0.6,
    arrow_length           = 0.18,
    label_size             = 3.0,
    label_halo             = TRUE,
    crosshair_color        = "grey75",
    legend_title           = "Category",
    show_variance_subtitle = TRUE,
    seed                   = 42L
) {
  cliplot_type(
    name = "pca_biplot",
    data = function(settings, ...) {
      df <- settings$data
      if (is.null(df)) {
        stop("type_pca_biplot requires a numeric data frame or matrix.", call. = FALSE)
      }
      if (is.matrix(df)) df <- as.data.frame(df)

      # Detect whether precomputed loadings (PC1/PC2 columns) were supplied
      pcx_col <- paste0("PC", pc_x)
      pcy_col <- paste0("PC", pc_y)
      is_precomputed <- all(c(pcx_col, pcy_col) %in% names(df)) &&
        any(c("feature", "metric", "label", "variable") %in% tolower(names(df)))

      if (is_precomputed) {
        loadings <- df
        loadings$..x.. <- as.numeric(loadings[[pcx_col]])
        loadings$..y.. <- as.numeric(loadings[[pcy_col]])
        lbl_col <- names(loadings)[tolower(names(loadings)) %in% c("label", "feature", "metric", "variable")][1]
        loadings$..label.. <- as.character(loadings[[lbl_col]])
        grp_col <- names(loadings)[tolower(names(loadings)) %in% c("category", "group", "class")][1]
        loadings$..group.. <- if (!is.na(grp_col)) as.factor(loadings[[grp_col]]) else factor("Feature")
        var_x <- attr(df, "var_x")
        var_y <- attr(df, "var_y")
      } else {
        num_cols <- names(df)[vapply(df, is.numeric, logical(1))]
        if (length(num_cols) < 2L) {
          stop("type_pca_biplot requires at least 2 numeric columns.", call. = FALSE)
        }
        mat <- stats::na.omit(as.matrix(df[, num_cols, drop = FALSE]))
        if (nrow(mat) < 3L) {
          stop("type_pca_biplot requires at least 3 complete rows.", call. = FALSE)
        }

        pca_fit <- stats::prcomp(mat, center = center, scale. = scale.)
        var_prop <- (pca_fit$sdev^2) / sum(pca_fit$sdev^2) * 100
        var_x <- var_prop[pc_x]
        var_y <- var_prop[pc_y]

        rot <- pca_fit$rotation
        feat_names <- rownames(rot)

        # Resolve display labels
        disp_labels <- feat_names
        if (!is.null(feature_labels)) {
          if (!is.null(names(feature_labels))) {
            matched <- feature_labels[feat_names]
            disp_labels <- ifelse(is.na(matched), feat_names, unname(matched))
          } else if (length(feature_labels) == length(feat_names)) {
            disp_labels <- as.character(feature_labels)
          }
        }

        # Resolve feature categories
        grp_vec <- rep("Feature", length(feat_names))
        if (!is.null(feature_groups)) {
          if (!is.null(names(feature_groups))) {
            matched_g <- feature_groups[feat_names]
            grp_vec <- ifelse(is.na(matched_g), "Other", unname(as.character(matched_g)))
            lvl_ord <- unique(c(unname(as.character(feature_groups)), grp_vec))
            grp_fac <- factor(grp_vec, levels = intersect(lvl_ord, unique(grp_vec)))
          } else if (length(feature_groups) == length(feat_names)) {
            grp_fac <- factor(feature_groups)
          } else {
            grp_fac <- factor(grp_vec)
          }
        } else {
          grp_fac <- factor(grp_vec)
        }

        loadings <- data.frame(
          feature   = feat_names,
          ..x..     = as.numeric(rot[, pc_x]),
          ..y..     = as.numeric(rot[, pc_y]),
          ..label.. = disp_labels,
          ..group.. = grp_fac,
          stringsAsFactors = FALSE
        )
      }

      settings$biplot_data            <- loadings
      settings$biplot_var_x           <- var_x
      settings$biplot_var_y           <- var_y
      settings$biplot_pc_x            <- pc_x
      settings$biplot_pc_y            <- pc_y
      settings$biplot_group_colors    <- group_colors
      settings$biplot_arrow_width     <- arrow_width
      settings$biplot_arrow_length    <- arrow_length
      settings$biplot_label_size      <- label_size
      settings$biplot_label_halo      <- label_halo
      settings$biplot_crosshair_color <- crosshair_color
      settings$biplot_legend_title    <- legend_title
      settings$biplot_seed            <- seed

      # Auto-populate axis labels and variance subtitle if not explicitly set
      if (is.null(settings$xlab)) {
        settings$xlab <- if (!is.null(var_x)) {
          sprintf("PC%d (%.1f%% variance)", pc_x, var_x)
        } else {
          sprintf("PC%d", pc_x)
        }
      }
      if (is.null(settings$ylab)) {
        settings$ylab <- if (!is.null(var_y)) {
          sprintf("PC%d (%.1f%% variance)", pc_y, var_y)
        } else {
          sprintf("PC%d", pc_y)
        }
      }
      if (isTRUE(show_variance_subtitle) && is.null(settings$subtitle) && !is.null(var_x) && !is.null(var_y)) {
        settings$subtitle <- sprintf(
          "PC%d (%.1f%%) + PC%d (%.1f%%) = %.1f%% variance explained",
          pc_x, var_x, pc_y, var_y, var_x + var_y
        )
      }
    },

    draw = function(data, mapping, settings, ...) {
      df <- settings$biplot_data
      if (is.null(df) || nrow(df) == 0L) return(ggplot2::ggplot())

      has_groups <- length(unique(df$..group..)) > 1L

      # Resolve palette
      pal_vals <- settings$biplot_group_colors
      if (is.null(pal_vals)) {
        n_grp <- length(levels(df$..group..))
        pal_nm <- settings$palette %||% "okabe_ito"
        if (is.character(pal_nm) && length(pal_nm) == 1L) {
          pal_vals <- get_cli_palette(pal_nm, n_grp)
          # Avoid pure black as first arrow color when using okabe_ito
          if (identical(pal_nm, "okabe_ito") && n_grp <= 6L) {
            ok_cols <- c("#0072B2", "#D55E00", "#009E73", "#E69F00", "#CC79A7", "#56B4E9")
            pal_vals <- ok_cols[seq_len(n_grp)]
          }
        } else if (is.character(pal_nm)) {
          pal_vals <- rep_len(pal_nm, n_grp)
        } else {
          pal_vals <- c("#0072B2", "#D55E00", "#009E73", "#E69F00", "#CC79A7", "#56B4E9")[seq_len(n_grp)]
        }
        names(pal_vals) <- levels(df$..group..)
      }

      p <- ggplot2::ggplot(df, ggplot2::aes(x = .data[["..x.."]], y = .data[["..y.."]])) +
        ggplot2::geom_vline(
          xintercept = 0, linewidth = 0.35, linetype = "dashed",
          color = settings$biplot_crosshair_color
        ) +
        ggplot2::geom_hline(
          yintercept = 0, linewidth = 0.35, linetype = "dashed",
          color = settings$biplot_crosshair_color
        ) +
        ggplot2::geom_segment(
          ggplot2::aes(
            x = 0, y = 0,
            xend = .data[["..x.."]], yend = .data[["..y.."]],
            color = .data[["..group.."]]
          ),
          linewidth = settings$biplot_arrow_width,
          arrow = grid::arrow(
            length = grid::unit(settings$biplot_arrow_length, "cm"),
            type   = "closed"
          )
        )

      if (isTRUE(settings$biplot_label_halo)) {
        p <- p + ggrepel::geom_text_repel(
          ggplot2::aes(label = .data[["..label.."]], color = .data[["..group.."]]),
          size               = settings$biplot_label_size,
          fontface           = "bold",
          box.padding        = 0.35,
          point.padding      = 0.25,
          max.overlaps       = Inf,
          min.segment.length = 0,
          segment.size       = 0.25,
          segment.color      = "grey60",
          bg.color           = "white",
          bg.r               = 0.12,
          seed               = settings$biplot_seed,
          show.legend        = FALSE
        )
      } else {
        p <- p + ggrepel::geom_text_repel(
          ggplot2::aes(label = .data[["..label.."]], color = .data[["..group.."]]),
          size               = settings$biplot_label_size,
          fontface           = "bold",
          box.padding        = 0.35,
          point.padding      = 0.25,
          max.overlaps       = Inf,
          min.segment.length = 0,
          segment.size       = 0.25,
          segment.color      = "grey60",
          seed               = settings$biplot_seed,
          show.legend        = FALSE
        )
      }

      p <- p +
        ggplot2::scale_color_manual(
          values = pal_vals,
          name   = settings$biplot_legend_title
        ) +
        ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0.14, 0.14))) +
        ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.14, 0.14)))

      if (!has_groups) {
        p <- p + ggplot2::theme(legend.position = "none")
      }

      p
    }
  )
}
