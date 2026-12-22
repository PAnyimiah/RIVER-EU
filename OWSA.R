
plot_owsa_tornado <- function(
    owsa_data,
    basecase_value,
    strategy = NULL,
    parameter_labels = NULL,
    n_params = 10,
    title = NULL,
    x_label = "Incremental Net Monetary Benefit (\u20ac)",
    low_colour = "#00989D",
    high_colour = "#CB4D42",
    bar_width = 11,
    break_width = NULL,
    minor_break_width = NULL
) {
  
  required_columns <- c("parameter", "param_val", "outcome_val")
  missing_columns <- setdiff(required_columns, names(owsa_data))
  if (length(missing_columns) > 0) {
    stop("Missing required columns: ", paste(missing_columns, collapse = ", "))
  }
  
  plot_data <- owsa_data %>%
    dplyr::filter(!is.na(parameter), !is.na(param_val), !is.na(outcome_val))
  
  # Filter to one strategy where applicable
  if (!is.null(strategy)) {
    if (!"strategy" %in% names(plot_data)) {
      stop("`strategy` was specified, but the dataset does not contain a `strategy` column.")
    }
    plot_data <- plot_data %>% dplyr::filter(.data$strategy == .env$strategy)
  }
  
  if (nrow(plot_data) == 0) {
    stop("No observations remain after filtering.")
  }
  
  # A single outcome must remain per parameter value (i.e. one strategy)
  if (anyDuplicated(plot_data[c("parameter", "param_val")]) > 0) {
    stop("More than one outcome exists for some parameter values. ",
         "Filter the data to one strategy before plotting.")
  }
  
  # Outcome at the lowest/highest sampled value of each parameter,
  # ranked by swing, keeping the n_params most influential.
  tornado_data <- plot_data %>%
    dplyr::group_by(parameter) %>%
    dplyr::summarise(
      param_val_min  = min(param_val),
      param_val_max  = max(param_val),
      outcome_at_min = outcome_val[which.min(param_val)],
      outcome_at_max = outcome_val[which.max(param_val)],
      .groups = "drop"
    ) %>%
    dplyr::mutate(total_range = abs(outcome_at_max - outcome_at_min)) %>%
    dplyr::slice_max(total_range, n = n_params, with_ties = FALSE) %>%
    dplyr::arrange(total_range)   # smallest first -> most influential ends up on top
  
  # Readable labels, ordered so the most influential parameter sits on top
  display_labels <- if (is.null(parameter_labels)) {
    as.character(tornado_data$parameter)
  } else {
    dplyr::recode(as.character(tornado_data$parameter),
                  !!!parameter_labels,
                  .default = as.character(tornado_data$parameter))
  }
  tornado_data$parameter_display <- factor(display_labels, levels = display_labels)
  
  tornado_long <- tornado_data %>%
    dplyr::select(parameter_display, outcome_at_min, outcome_at_max) %>%
    tidyr::pivot_longer(
      c(outcome_at_min, outcome_at_max),
      names_to = "parameter_bound",
      values_to = "outcome_val"
    ) %>%
    dplyr::mutate(
      parameter_bound = dplyr::recode(
        parameter_bound,
        outcome_at_min = "Minimum parameter value",
        outcome_at_max = "Maximum parameter value"
      )
    )
  
  # Optional fixed-width axis breaks spanning the data (incl. base case and 0)
  x_breaks <- ggplot2::waiver()
  x_minor  <- ggplot2::waiver()
  if (!is.null(break_width)) {
    span <- range(c(tornado_long$outcome_val, basecase_value, 0))
    lo <- floor(span[1] / break_width)   * break_width
    hi <- ceiling(span[2] / break_width) * break_width
    x_breaks <- seq(lo, hi, by = break_width)
    if (!is.null(minor_break_width)) {
      x_minor <- seq(lo, hi, by = minor_break_width)
    }
  }
  
  p <- ggplot2::ggplot(tornado_long, ggplot2::aes(y = parameter_display)) +
    # Each side drawn from the base case to the corresponding outcome
    ggplot2::geom_segment(
      ggplot2::aes(x = basecase_value, xend = outcome_val,
                   yend = parameter_display, colour = parameter_bound),
      linewidth = bar_width, lineend = "butt"
    ) +
    ggplot2::geom_vline(xintercept = basecase_value, linewidth = 0.8, colour = "black") +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.6, colour = "grey40") +
    ggplot2::scale_colour_manual(
      values = c("Minimum parameter value" = low_colour,
                 "Maximum parameter value" = high_colour),
      name = NULL
    ) +
    ggplot2::scale_x_continuous(
      breaks = x_breaks, minor_breaks = x_minor,
      labels = scales::label_comma()
    ) +
    ggplot2::labs(title = title, x = x_label, y = NULL) +
    ggplot2::theme_bw() +
    ggplot2::theme(
      plot.title         = ggplot2::element_text(size = 14),
      axis.title         = ggplot2::element_text(size = 12),
      axis.text.x        = ggplot2::element_text(angle = 45, hjust = 1),
      panel.border       = ggplot2::element_rect(colour = "black", fill = NA, linewidth = 0.8),
      panel.grid.major.x = ggplot2::element_line(colour = "grey85", linewidth = 0.4),
      panel.grid.minor.x = ggplot2::element_line(colour = "grey88", linewidth = 0.3),
      panel.grid.major.y = ggplot2::element_line(colour = "grey85", linewidth = 0.4),
      panel.grid.minor.y = ggplot2::element_line(colour = "grey88", linewidth = 0.3),
      legend.position    = "right"
    )
  
  attr(p, "tornado_data") <- tornado_data
  p
}

p_m <- plot_owsa_tornado(
  owsa_data = owsa_NL_m,
  strategy = "RIVER.EU",
  basecase_value = basecase_inmb_m,
  title = "One-way Sensitivity Analysis – Moroccan Community"
)

p_m

p_t <- plot_owsa_tornado(
  owsa_data = owsa_NL_t,
  strategy = "RIVER.EU",
  basecase_value = basecase_inmb_t,
  title = "One-way Sensitivity Analysis – Turkish Community"
)

p_t

p_p <- plot_owsa_tornado(
  owsa_data = owsa_PL,
  strategy = "RIVER.EU",
  basecase_value = basecase_inmb_p,
  title = "One-way Sensitivity Analysis – Ukrainian Migrants Community"
)

p_p

p_s <- plot_owsa_tornado(
  owsa_data = owsa_SL,
  strategy = "RIVER.EU",
  basecase_value = basecase_inmb_s,
  title = "One-way Sensitivity Analysis – Marginalised Roma Community"
)

p_s

p_g <- plot_owsa_tornado(
  owsa_data = owsa_GR,
  strategy = "RIVER.EU",
  basecase_value = basecase_inmb_g,
  title = "One-way Sensitivity Analysis – Migrants Community"
)

p_g
