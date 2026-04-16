#' Plot AMCE estimates
#'
#' @description Produces a coefficient plot of AMCE estimates with confidence
#'   intervals, faceted by attribute.
#'
#' @param data A data.frame of AMCE results, as returned by [cj_amce()],
#'   or multiple results row-bound together.
#' @param color_var Character string. Column name to map to colour aesthetic
#'   (e.g. `"condition"`). Default `NULL` uses a single colour.
#' @param color_values Optional named vector of colour values for the colour
#'   scale (passed to [ggplot2::scale_color_manual()]).
#' @param ci Numeric. Width of confidence interval in standard errors
#'   (default 1.96 for a 95 percent CI).
#'
#' @return A ggplot2 object.
#'
#' @export
plot_amce <- function(data, color_var = NULL, color_values = NULL, ci = 1.96) {

  data <- data[data$term != "(Intercept)", ]

  if (is.null(color_var)) {
    p <- ggplot2::ggplot(data, ggplot2::aes(
      x = .data$estimate, y = .data$level,
      xmin = .data$estimate - ci * .data$std.error,
      xmax = .data$estimate + ci * .data$std.error
    ))
  } else {
    p <- ggplot2::ggplot(data, ggplot2::aes(
      x = .data$estimate, y = .data$level,
      xmin = .data$estimate - ci * .data$std.error,
      xmax = .data$estimate + ci * .data$std.error,
      color = as.factor(.data[[color_var]])
    ))
  }

  p <- p +
    ggplot2::geom_vline(linetype = "dashed", xintercept = 0,
                         color = "grey50") +
    ggplot2::geom_point(position = ggplot2::position_dodge(width = 0.7)) +
    ggplot2::geom_errorbar(
      position = ggplot2::position_dodge(width = 0.7), height = 0,
      orientation = "y"
    ) +
    ggplot2::facet_grid(attribute ~ ., scales = "free_y", space = "free") +
    ggplot2::labs(color = "Condition", x = "Estimate", y = "") +
    ggplot2::theme_bw() +
    ggplot2::theme(
      legend.position = "bottom",
      panel.grid.minor = ggplot2::element_blank(),
      panel.border = ggplot2::element_blank(),
      text = ggplot2::element_text(size = 14)
    )

  if (!is.null(color_values)) {
    p <- p + ggplot2::scale_color_manual(values = color_values)
  }

  return(p)
}


#' Plot AMCE estimate trajectories across rounds
#'
#' @description Plots AMCE estimates (with confidence ribbons) across rounds
#'   or cumulative profiles, faceted by attribute-level.
#'
#' @param data A data.frame as returned by [cj_amce_by_round()] or
#'   [cj_amce_incremental()].
#' @param x_var Character string. Column name for the x-axis (e.g. `"round"`,
#'   `"profiles"`).
#' @param color_var Character string. Column name to map to colour (e.g.
#'   `"condition"`).
#' @param ci Numeric. Width of confidence interval in standard errors
#'   (default 1.96).
#'
#' @return A ggplot2 object.
#'
#' @export
plot_amce_trajectory <- function(data, x_var = "round",
                                  color_var = "condition", ci = 1.96) {

  ggplot2::ggplot(data, ggplot2::aes(
    x = .data[[x_var]], y = .data$estimate,
    color = as.factor(.data[[color_var]]),
    fill = as.factor(.data[[color_var]])
  )) +
    ggplot2::geom_hline(yintercept = 0, linewidth = 0.5, linetype = "dashed") +
    ggplot2::geom_line() +
    ggplot2::geom_point() +
    ggplot2::geom_ribbon(
      ggplot2::aes(
        ymin = .data$estimate - ci * .data$std.error,
        ymax = .data$estimate + ci * .data$std.error
      ),
      alpha = 0.3, color = NA
    ) +
    ggplot2::facet_wrap(
      ~ interaction(.data$attribute, .data$level, sep = ": "),
      scales = "free",
      labeller = ggplot2::label_wrap_gen(width = 25)
    ) +
    ggplot2::labs(x = x_var, y = "AMCE estimate", color = "Condition",
                   fill = "Condition") +
    ggplot2::theme_minimal() +
    ggplot2::theme(legend.position = "bottom",
                    strip.text = ggplot2::element_text(size = 8))
}
