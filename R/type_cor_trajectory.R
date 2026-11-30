# ===========================================================================
# cliomicplot: Longitudinal Correlation Trajectory Plot Type
# Tracks changes in bivariate correlation (Pearson r or Spearman rho) over time
# with Fisher z-transformed confidence intervals and statistical testing.
# ===========================================================================

#' Longitudinal Correlation Trajectory Plot Type
#'
#' @description
#' Visualizes the evolution of bivariate correlation (Pearson \eqn{r} or Spearman \eqn{\rho})
#' across longitudinal study visits, clinical milestones, or experimental time courses.
#' Calculates exact Fisher \eqn{z}-transformed confidence intervals (Fisher 1921; Bonett & Wright 2000)
#' and evaluates whether biomarker-endpoint co-regulation changes or decouples under therapy.
#'
#' @param method Character correlation metric: \code{"pearson"} (default) or \code{"spearman"}.
#' @param conf_level Numeric confidence level for Fisher \eqn{z} intervals (default 0.95).
#' @param show_ci Logical. If TRUE (default), displays confidence intervals.
#' @param ci_type Type of confidence interval display: \code{"errorbar"} (default), \code{"ribbon"}, or \code{"both"}.
#' @param errorbar_width Numeric width of confidence interval crossbars (default 0.15).
#' @param errorbar_lwd Numeric line width of error bars (default 0.85).
#' @param ribbon_alpha Numeric transparency for confidence interval shaded ribbons (default 0.18).
#' @param point_size Numeric size of trajectory points (default 3.4).
#' @param point_shape Numeric point shape (default 21, filled circle).
#' @param point_fill Character fill color for points (default \code{"white"}).
#' @param line_width Numeric width of connecting trajectory lines (default 1.0).
#' @param line_type Line type for trajectory lines (default \code{"solid"}).
#' @param dodge Numeric dodging width between multiple groups (default 0.15).
#' @param show_p Logical. If TRUE (default), displays formatted p-values.
#' @param show_r Logical. If TRUE (default), displays correlation coefficient values.
#' @param ref_line Numeric y-intercept for reference line (default 0, or NULL to omit).
#' @param ref_line_color Color for reference line (default \code{"grey60"}).
#' @param ref_line_type Line type for reference line (default \code{"dashed"}).
#' @param y_limits Numeric vector of length 2 specifying y-axis limits (default \code{c(-1, 1)}).
#' @param xlab Character x-axis label (default \code{"Study Visit / Timeline"}).
#' @param ylab Character y-axis label (default \code{"Correlation Coefficient (r)"}).
#' @param label_size Font size for correlation text annotations (default 2.8).
#'
#' @return A \code{cliplot_type} object for use with \code{\link{cliplot}}.
#'
#' @export
#' @examples
#' \dontrun{
#' # From raw patient-level longitudinal data:
#' cliplot(TumorBurden ~ ctDNA | Visit, data = df_long,
#'         type = type_cor_trajectory(method = "pearson"))
#'
#' # Comparing correlation trajectories across treatment arms:
#' cliplot(Score ~ Biomarker | Visit, data = df_trial,
#'         by = "Treatment",
#'         type = type_cor_trajectory(ci_type = "both"))
#' }
type_cor_trajectory = function(
    method         = c("pearson", "spearman"),
    conf_level     = 0.95,
    show_ci        = TRUE,
    ci_type        = c("errorbar", "ribbon", "both"),
    errorbar_width = 0.15,
    errorbar_lwd   = 0.85,
    ribbon_alpha   = 0.18,
    point_size     = 3.4,
    point_shape    = 21,
    point_fill     = "white",
    line_width     = 1.0,
    line_type      = "solid",
    dodge          = 0.15,
    show_p         = TRUE,
    show_r         = TRUE,
    ref_line       = 0,
    ref_line_color = "grey60",
    ref_line_type  = "dashed",
    y_limits       = c(-1, 1),
    xlab           = "Study Visit / Timeline",
    ylab           = NULL,
    label_size     = 2.8
) {
  method  <- match.arg(method)
  ci_type <- match.arg(ci_type)

  if (is.null(ylab)) {
    ylab <- if (method == "spearman") "Spearman Rank Correlation (\u03c1)" else "Pearson Correlation Coefficient (r)"
  }

  cliplot_type(
    name = "cor_trajectory",
    data = function(settings, ...) {
      df <- settings$data

      # -------------------------------------------------------------
      # 1. Resolve Variables: x, y, time, and optional group
      # -------------------------------------------------------------
      raw_x <- settings$x
      raw_y <- settings$y
      raw_by <- settings$by

      # Check if input is a precomputed correlation summary table
      is_precomputed <- FALSE
      if (!is.null(df) && is.data.frame(df)) {
        col_names_lower <- tolower(names(df))
        has_r_col <- any(col_names_lower %in% c("r", "cor", "rho", "estimate", "correlation"))
        has_time_col <- any(col_names_lower %in% c("visit", "time", "timepoint", "week", "month", "day", "timeline"))
        if (has_r_col && has_time_col && (!is.numeric(raw_x) || length(unique(raw_x)) <= 15)) {
          is_precomputed <- TRUE
        }
      }

      if (is_precomputed) {
        # Extract precomputed fields
        nms <- names(df)
        nms_l <- tolower(nms)
        r_col    <- nms[which(nms_l %in% c("r", "cor", "rho", "estimate", "correlation"))[1]]
        t_col    <- nms[which(nms_l %in% c("visit", "time", "timepoint", "week", "month", "day", "timeline"))[1]]
        cil_col  <- nms[which(nms_l %in% c("ci_lower", "lower", "ymin", "cil"))[1]]
        ciu_col  <- nms[which(nms_l %in% c("ci_upper", "upper", "ymax", "ciu"))[1]]
        p_col    <- nms[which(nms_l %in% c("p", "p_val", "pval", "p.value", "p_value"))[1]]
        n_col    <- nms[which(nms_l %in% c("n", "n_pts", "n_patients", "count"))[1]]
        grp_col  <- nms[which(nms_l %in% c("group", "treatment", "arm", "cohort", "condition"))[1]]

        t_vals <- df[[t_col]]
        t_levels <- if (is.factor(t_vals)) levels(t_vals) else unique(as.character(t_vals))
        t_fac <- factor(as.character(t_vals), levels = t_levels)

        grp_vals <- if (!is.na(grp_col)) factor(df[[grp_col]]) else factor("Cohort")

        res_df <- data.frame(
          time_fac = t_fac,
          time_num = as.numeric(t_fac),
          group    = grp_vals,
          r        = as.numeric(df[[r_col]]),
          p_val    = if (!is.na(p_col)) as.numeric(df[[p_col]]) else NA_real_,
          ci_lower = if (!is.na(cil_col)) as.numeric(df[[cil_col]]) else NA_real_,
          ci_upper = if (!is.na(ciu_col)) as.numeric(df[[ciu_col]]) else NA_real_,
          n        = if (!is.na(n_col)) as.numeric(df[[n_col]]) else NA_real_,
          stringsAsFactors = FALSE
        )
      } else {
        # Raw patient-level longitudinal bivariate data
        # settings$y = biomarker 1, settings$x = biomarker 2, settings$by = time / visit
        val_y <- as.numeric(raw_y)
        val_x <- as.numeric(raw_x)

        # Time variable
        time_vals <- if (!is.null(raw_by)) raw_by else if (!is.null(df) && "Visit" %in% names(df)) df$Visit else if (!is.null(df) && "Time" %in% names(df)) df$Time else NULL
        if (is.null(time_vals)) {
          stop("type_cor_trajectory requires a longitudinal time/visit variable passed via formula ('y ~ x | Visit') or 'by = ...'", call. = FALSE)
        }

        t_levels <- if (is.factor(time_vals)) levels(time_vals) else unique(as.character(time_vals))
        t_fac <- factor(as.character(time_vals), levels = t_levels)

        # Optional group/treatment arm
        grp_vals <- factor("Cohort")
        if (!is.null(settings$group)) {
          grp_vals <- factor(settings$group)
        } else if (!is.null(df) && "Treatment" %in% names(df)) {
          grp_vals <- factor(df$Treatment)
        } else if (!is.null(df) && "Group" %in% names(df)) {
          grp_vals <- factor(df$Group)
        } else if (!is.null(df) && "Arm" %in% names(df)) {
          grp_vals <- factor(df$Arm)
        }

        # Build calculation chunks
        calc_df <- data.frame(
          x = val_x,
          y = val_y,
          time_fac = t_fac,
          group = grp_vals,
          stringsAsFactors = FALSE
        )
        calc_df <- calc_df[!is.na(calc_df$x) & !is.na(calc_df$y) & !is.na(calc_df$time_fac), ]

        crit_z <- stats::qnorm(1 - (1 - conf_level) / 2)

        chunk_list <- split(calc_df, list(calc_df$group, calc_df$time_fac), drop = TRUE)
        rows <- lapply(chunk_list, function(chunk) {
          grp <- chunk$group[1]
          tf  <- chunk$time_fac[1]
          n   <- nrow(chunk)

          if (n < 4) {
            return(data.frame(
              time_fac = tf,
              time_num = which(t_levels == as.character(tf)),
              group    = grp,
              r        = NA_real_,
              p_val    = NA_real_,
              ci_lower = NA_real_,
              ci_upper = NA_real_,
              n        = n,
              stringsAsFactors = FALSE
            ))
          }

          ct <- tryCatch(
            stats::cor.test(chunk$x, chunk$y, method = method, conf.level = conf_level),
            error = function(e) NULL
          )

          if (is.null(ct)) {
            r_est <- NA_real_
            pval  <- NA_real_
            cil   <- NA_real_
            ciu   <- NA_real_
          } else {
            r_est <- as.numeric(ct$estimate)
            pval  <- ct$p.value

            # Fisher z transformation
            z_val <- 0.5 * log((1 + r_est) / pmax(1 - r_est, 1e-6))
            if (method == "pearson") {
              se_z <- 1 / sqrt(n - 3)
            } else {
              # Fieller, Hartley, Pearson / Bonett & Wright (2000) for Spearman rho
              se_z <- sqrt((1 + (r_est^2) / 2) / (n - 3))
            }
            cil <- tanh(z_val - crit_z * se_z)
            ciu <- tanh(z_val + crit_z * se_z)
          }

          data.frame(
            time_fac = tf,
            time_num = which(t_levels == as.character(tf)),
            group    = grp,
            r        = r_est,
            p_val    = pval,
            ci_lower = cil,
            ci_upper = ciu,
            n        = n,
            stringsAsFactors = FALSE
          )
        })

        res_df <- do.call(rbind, rows)
      }

      # Format text labels
      res_df$label <- ""
      for (i in seq_len(nrow(res_df))) {
        r_val <- res_df$r[i]
        p_val <- res_df$p_val[i]
        if (is.na(r_val)) next

        r_str <- sprintf("r = %.2f", r_val)
        p_str <- if (!is.na(p_val)) {
          if (p_val < 0.001) sprintf("p = %.1e", p_val) else sprintf("p = %.3f", p_val)
        } else ""

        if (isTRUE(show_r) && isTRUE(show_p) && nzchar(p_str)) {
          res_df$label[i] <- paste0(r_str, "\n(", p_str, ")")
        } else if (isTRUE(show_r)) {
          res_df$label[i] <- r_str
        } else if (isTRUE(show_p) && nzchar(p_str)) {
          res_df$label[i] <- p_str
        }
      }

      # Ensure correct ordering
      res_df <- res_df[order(res_df$group, res_df$time_num), ]

      settings$cor_traj_data   <- res_df
      settings$time_levels     <- t_levels
      settings$method          <- method
      settings$conf_level      <- conf_level
      settings$show_ci         <- show_ci
      settings$ci_type         <- ci_type
      settings$errorbar_width  <- errorbar_width
      settings$errorbar_lwd    <- errorbar_lwd
      settings$ribbon_alpha    <- ribbon_alpha
      settings$point_size      <- point_size
      settings$point_shape     <- point_shape
      settings$point_fill      <- point_fill
      settings$line_width      <- line_width
      settings$line_type       <- line_type
      settings$dodge           <- dodge
      settings$show_p          <- show_p
      settings$show_r          <- show_r
      settings$ref_line        <- ref_line
      settings$ref_line_color  <- ref_line_color
      settings$ref_line_type   <- ref_line_type
      settings$y_limits        <- y_limits
      settings$xlab            <- xlab
      settings$ylab            <- ylab
      settings$label_size      <- label_size
    },

    draw = function(data, mapping, settings, ...) {
      df <- settings$cor_traj_data
      if (is.null(df) || nrow(df) == 0) {
        stop("type_cor_trajectory: no valid data to render.", call. = FALSE)
      }

      u_groups <- unique(as.character(df$group))
      has_multigroup <- length(u_groups) > 1

      pd <- if (has_multigroup && settings$dodge > 0) {
        ggplot2::position_dodge(width = settings$dodge)
      } else {
        ggplot2::position_identity()
      }

      p <- ggplot2::ggplot(df, ggplot2::aes(
        x = .data[["time_num"]],
        y = .data[["r"]],
        group = .data[["group"]],
        color = .data[["group"]],
        fill  = .data[["group"]]
      ))

      # Reference horizontal line (e.g. at r = 0)
      if (!is.null(settings$ref_line)) {
        p <- p + ggplot2::geom_hline(
          yintercept = settings$ref_line,
          linetype   = settings$ref_line_type,
          color      = settings$ref_line_color,
          linewidth  = 0.55
        )
      }

      # Confidence Intervals
      if (isTRUE(settings$show_ci)) {
        # Shaded ribbon
        if (settings$ci_type %in% c("ribbon", "both")) {
          p <- p + ggplot2::geom_ribbon(
            ggplot2::aes(ymin = .data[["ci_lower"]], ymax = .data[["ci_upper"]]),
            alpha    = settings$ribbon_alpha,
            linetype = 0,
            position = pd,
            show.legend = FALSE
          )
        }

        # Error crossbars
        if (settings$ci_type %in% c("errorbar", "both")) {
          p <- p + ggplot2::geom_errorbar(
            ggplot2::aes(ymin = .data[["ci_lower"]], ymax = .data[["ci_upper"]]),
            width     = settings$errorbar_width,
            linewidth = settings$errorbar_lwd,
            position  = pd,
            show.legend = FALSE
          )
        }
      }

      # Trajectory line
      p <- p + ggplot2::geom_line(
        linewidth = settings$line_width,
        linetype  = settings$line_type,
        position  = pd
      )

      # Points
      if (settings$point_shape %in% 21:25) {
        # Filled point shapes
        p <- p + ggplot2::geom_point(
          shape       = settings$point_shape,
          size        = settings$point_size,
          stroke      = 1.1,
          position    = pd,
          show.legend = has_multigroup
        )
      } else {
        p <- p + ggplot2::geom_point(
          shape       = settings$point_shape,
          size        = settings$point_size,
          position    = pd,
          show.legend = has_multigroup
        )
      }

      # Text annotations (r and p-value)
      if (any(nzchar(df$label))) {
        # Position label slightly above upper CI or point
        df$label_y <- ifelse(!is.na(df$ci_upper), df$ci_upper + 0.08, df$r + 0.08)
        p <- p + ggplot2::geom_text(
          data = df,
          ggplot2::aes(
            x = .data[["time_num"]],
            y = .data[["label_y"]],
            label = .data[["label"]],
            color = .data[["group"]]
          ),
          size       = settings$label_size,
          lineheight = 0.85,
          position   = pd,
          show.legend = FALSE
        )
      }

      # Discrete X-axis formatting matching visits
      u_times <- df[!duplicated(df$time_num), ]
      u_times <- u_times[order(u_times$time_num), ]
      p <- p +
        ggplot2::scale_x_continuous(
          breaks = u_times$time_num,
          labels = u_times$time_fac,
          expand = ggplot2::expansion(mult = c(0.08, 0.10))
        ) +
        ggplot2::labs(
          x = settings$xlab,
          y = settings$ylab,
          color = if (has_multigroup) "Cohort" else NULL,
          fill  = if (has_multigroup) "Cohort" else NULL
        )

      # Y-axis bounds
      if (!is.null(settings$y_limits)) {
        p <- p + ggplot2::coord_cartesian(ylim = settings$y_limits)
      }

      # Single group legend suppression
      if (!has_multigroup) {
        p <- p + ggplot2::theme(legend.position = "none")
      }

      p
    }
  )
}

#' Statistical Test for Difference Between Longitudinal Correlations
#'
#' @description
#' Evaluates whether the bivariate correlation between two variables changes significantly
#' across two time points or between two experimental arms. Computes Fisher's \eqn{z} difference
#' test with two-sided \eqn{P}-value.
#'
#' @param r1 Numeric correlation coefficient at time point 1 (or cohort 1).
#' @param r2 Numeric correlation coefficient at time point 2 (or cohort 2).
#' @param n1 Sample size at time point 1 (or cohort 1).
#' @param n2 Sample size at time point 2 (default equal to \code{n1}).
#'
#' @return A list with class \code{"cli_cor_test"} containing:
#' \itemize{
#'   \item \code{delta_r}: Difference in correlation coefficients (\eqn{r_2 - r_1}).
#'   \item \code{z}: Standardized \eqn{Z} test statistic.
#'   \item \code{p_value}: Two-sided \eqn{P}-value testing \eqn{H_0: \rho_1 = \rho_2}.
#'   \item \code{conf_int}: 95\% confidence interval for the difference.
#' }
#' @export
#' @examples
#' # Compare correlation at Baseline (r = 0.82, n = 45) vs Week 8 (r = 0.05, n = 45):
#' cli_cor_diff_test(r1 = 0.82, r2 = 0.05, n1 = 45)
cli_cor_diff_test = function(r1, r2, n1, n2 = n1) {
  if (n1 <= 3 || n2 <= 3) {
    stop("Sample size n must be greater than 3 for Fisher z test.", call. = FALSE)
  }

  z1 <- 0.5 * log((1 + r1) / pmax(1 - r1, 1e-6))
  z2 <- 0.5 * log((1 + r2) / pmax(1 - r2, 1e-6))
  se_diff <- sqrt(1 / (n1 - 3) + 1 / (n2 - 3))

  z_stat  <- (z2 - z1) / se_diff
  p_val   <- 2 * (1 - stats::pnorm(abs(z_stat)))
  delta_r <- r2 - r1

  # CI on delta r via Fisher z
  ci_z_low <- (z2 - z1) - 1.96 * se_diff
  ci_z_upp <- (z2 - z1) + 1.96 * se_diff
  ci_r_low <- tanh(ci_z_low)
  ci_r_upp <- tanh(ci_z_upp)

  structure(
    list(
      delta_r  = delta_r,
      z        = z_stat,
      p_value  = p_val,
      conf_int = c(ci_r_low, ci_r_upp),
      n1       = n1,
      n2       = n2
    ),
    class = "cli_cor_test"
  )
}

#' @export
print.cli_cor_test = function(x, ...) {
  cat("--- Correlation Difference Test (Fisher z) ---\n")
  cat(sprintf("Delta r (r2 - r1) : %.4f\n", x$delta_r))
  cat(sprintf("Z statistic       : %.4f\n", x$z))
  cat(sprintf("P-value (2-sided) : %.3e\n", x$p_value))
  cat(sprintf("95%% CI of diff    : [%.4f, %.4f]\n", x$conf_int[1], x$conf_int[2]))
  invisible(x)
}
