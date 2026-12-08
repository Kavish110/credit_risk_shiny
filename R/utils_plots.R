# Shared plot styling and helpers, used by the EDA report and the app.
# Colours: two-series palette validated for colour-vision deficiency in light
# and dark mode (blue = no default, orange = default). Correlations use a
# blue <-> red diverging scale with a neutral grey midpoint.

#' Project colour palette
#'
#' @return A named list of colours.
#' @export
credit_palette <- function() {
  list(
    no = "#257de0",
    yes = "#f47230",
    accent = "#257de0",
    neutral = "#8c8c8c",
    diverging = c(low = "#257de0", mid = "#efefef", high = "#ec4647"),
    text = "#191919",
    text_muted = "#666666",
    grid = "#e6e6e6"
  )
}

#' ggplot2 theme for the project
#'
#' Minimal theme with recessive grid lines and no axis ticks. Text and grid
#' colours are left to the defaults so `thematic` can adapt them to dark mode
#' in the app.
#'
#' @param base_size Base font size.
#'
#' @return A ggplot2 theme.
#' @export
theme_credit <- function(base_size = 12) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(linewidth = 0.3),
      axis.ticks = ggplot2::element_blank(),
      # absolute sizes: relative ones get compounded when thematic is active
      axis.text = ggplot2::element_text(size = base_size - 1),
      axis.title = ggplot2::element_text(size = base_size),
      legend.text = ggplot2::element_text(size = base_size - 1),
      plot.title = ggplot2::element_text(face = "bold", size = base_size + 1),
      plot.title.position = "plot",
      plot.caption = ggplot2::element_text(hjust = 0, size = base_size - 2),
      plot.caption.position = "plot",
      legend.position = "top",
      legend.justification = "left",
      strip.text = ggplot2::element_text(face = "bold", hjust = 0)
    )
}

#' Default rate by segment
#'
#' @param df Data with a 0/1 integer or yes/no factor target.
#' @param var Column to group by (string).
#' @param target Name of the target column.
#'
#' @return A tibble with `segment`, `n`, `defaults` and `default_rate`.
#' @export
default_rate_by <- function(df, var, target = "default_next_month") {
  if (!var %in% names(df)) {
    rlang::abort(paste0("Column '", var, "' not found."))
  }
  y <- df[[target]]
  y <- if (is.factor(y)) as.integer(y == "yes") else as.integer(y)
  out <- dplyr::summarise(
    dplyr::group_by(tibble::tibble(segment = df[[var]], y = y), .data$segment),
    n = dplyr::n(),
    defaults = sum(.data$y),
    default_rate = mean(.data$y),
    .groups = "drop"
  )
  out
}

#' Bar chart of default rate by segment
#'
#' Bars show the default rate per segment, labelled with the rate; the axis
#' labels give the number of clients so small segments are not over-read. A
#' dashed line marks the overall rate.
#'
#' @param df Data with the target.
#' @param var Column to group by.
#' @param label Axis label for the segment variable.
#' @param min_n Segments with fewer clients are dropped (and noted).
#'
#' @return A ggplot object.
#' @export
plot_default_rate <- function(df, var, label = var, min_n = 0) {
  pal <- credit_palette()
  rates <- default_rate_by(df, var)
  overall <- sum(rates$defaults) / sum(rates$n)
  dropped <- sum(rates$n < min_n)
  rates <- rates[rates$n >= min_n, ]
  rates$segment <- factor(
    rates$segment,
    levels = rates$segment,
    labels = paste0(rates$segment, "\nn=", format(rates$n, big.mark = ",", trim = TRUE))
  )
  rates$text <- fmt_pct(rates$default_rate, digits = 0)
  caption <- sprintf("Dashed line: overall default rate (%.1f%%).", 100 * overall)
  if (dropped > 0) {
    caption <- paste(
      caption,
      sprintf("%d segment(s) with fewer than %d clients hidden.", dropped, min_n)
    )
  }
  ggplot2::ggplot(rates, ggplot2::aes(x = .data$segment, y = .data$default_rate)) +
    ggplot2::geom_hline(yintercept = overall, linetype = "dashed", colour = pal$neutral) +
    ggplot2::geom_col(fill = pal$yes, width = 0.6) +
    ggplot2::geom_label(
      ggplot2::aes(label = .data$text, fill = ggplot2::from_theme(paper)),
      vjust = -0.25, size = 3.2, border.colour = NA,
      label.padding = ggplot2::unit(0.3, "lines")
    ) +
    ggplot2::scale_y_continuous(
      labels = function(x) paste0(round(100 * x), "%"),
      expand = ggplot2::expansion(mult = c(0, 0.12))
    ) +
    ggplot2::labs(x = label, y = "Default rate", caption = caption) +
    theme_credit() +
    ggplot2::theme(panel.grid.major.x = ggplot2::element_blank())
}

#' Distribution of a numeric feature split by outcome
#'
#' Overlaid density curves for defaulters and non-defaulters.
#'
#' @param df Data with the target.
#' @param var Numeric column.
#' @param label Axis label.
#' @param log_scale Use a signed log10 scale (useful for skewed amounts).
#'
#' @return A ggplot object.
#' @export
plot_numeric_by_target <- function(df, var, label = var, log_scale = FALSE) {
  pal <- credit_palette()
  y <- df$default_next_month
  outcome <- if (is.factor(y)) as.character(y) else ifelse(y == 1, "yes", "no")
  plot_df <- tibble::tibble(
    value = df[[var]],
    outcome = factor(outcome, levels = c("no", "yes"), labels = c("No default", "Default"))
  )
  p <- ggplot2::ggplot(plot_df, ggplot2::aes(x = .data$value, colour = .data$outcome)) +
    ggplot2::geom_density(linewidth = 0.8, adjust = 1.2, key_glyph = "path") +
    ggplot2::scale_colour_manual(
      values = c("No default" = pal$no, "Default" = pal$yes),
      name = NULL
    ) +
    ggplot2::labs(x = label, y = "Density") +
    theme_credit()
  if (log_scale) {
    p <- p + ggplot2::scale_x_continuous(
      transform = scales::transform_pseudo_log(sigma = 1, base = 10),
      breaks = c(-1e5, -1e3, 0, 1e3, 1e4, 1e5, 1e6),
      labels = c("-100K", "-1K", "0", "1K", "10K", "100K", "1M")
    )
  } else {
    p <- p + ggplot2::scale_x_continuous(
      labels = scales::label_number(scale_cut = scales::cut_short_scale())
    )
  }
  p
}

#' Correlation heatmap
#'
#' @param df Data frame.
#' @param cols Numeric columns to correlate.
#'
#' @return A ggplot object.
#' @export
plot_correlation <- function(df, cols) {
  pal <- credit_palette()
  m <- stats::cor(df[cols], use = "pairwise.complete.obs")
  long <- tibble::tibble(
    x = factor(rep(colnames(m), each = nrow(m)), levels = cols),
    y = factor(rep(rownames(m), times = ncol(m)), levels = rev(cols)),
    r = as.vector(m)
  )
  ggplot2::ggplot(long, ggplot2::aes(x = .data$x, y = .data$y, fill = .data$r)) +
    ggplot2::geom_tile(colour = "white", linewidth = 0.6) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", .data$r)), size = 2.6) +
    ggplot2::scale_fill_gradient2(
      low = pal$diverging[["low"]], mid = pal$diverging[["mid"]], high = pal$diverging[["high"]],
      midpoint = 0, limits = c(-1, 1), name = "Correlation"
    ) +
    ggplot2::labs(x = NULL, y = NULL) +
    theme_credit() +
    ggplot2::theme(
      panel.grid = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1)
    )
}

#' Format a proportion as a percentage string
#'
#' @param x Numeric proportion.
#' @param digits Decimal places.
#'
#' @return Character vector.
#' @export
fmt_pct <- function(x, digits = 1) {
  ifelse(is.na(x), "-", paste0(formatC(100 * x, format = "f", digits = digits), "%"))
}

# ---- model performance (plotly) ----------------------------------------------

# Keep at most `n` points of a curve, always including the ends.
thin_curve <- function(df, n = 400) {
  if (nrow(df) <= n) {
    return(df)
  }
  df[unique(round(seq(1, nrow(df), length.out = n))), , drop = FALSE]
}

#' ROC and precision-recall curve points
#'
#' @param preds Predictions with `default_next_month` (factor, "yes" first)
#'   and `.pred_yes`.
#' @param n Maximum number of points kept per curve.
#'
#' @return A list with `roc` (columns `fpr`, `tpr`, `threshold`) and `pr`
#'   (`recall`, `precision`, `threshold`) tibbles and the AUCs.
#' @export
performance_curves <- function(preds, n = 400) {
  roc <- yardstick::roc_curve(preds, "default_next_month", ".pred_yes")
  pr <- yardstick::pr_curve(preds, "default_next_month", ".pred_yes")
  list(
    roc = thin_curve(tibble::tibble(
      fpr = 1 - roc$specificity, tpr = roc$sensitivity, threshold = roc$.threshold
    )[order(1 - roc$specificity, roc$sensitivity), ], n),
    pr = thin_curve(tibble::tibble(
      recall = pr$recall, precision = pr$precision, threshold = pr$.threshold
    ), n),
    roc_auc = yardstick::roc_auc_vec(preds$default_next_month, preds$.pred_yes),
    pr_auc = yardstick::pr_auc_vec(preds$default_next_month, preds$.pred_yes),
    base_rate = mean(preds$default_next_month == "yes")
  )
}

#' Binned calibration table
#'
#' Clients are split into equal sized bins of predicted probability; each bin
#' compares the mean predicted probability with the observed default rate.
#'
#' @param preds Predictions with `default_next_month` and `.pred_yes`.
#' @param bins Number of bins.
#'
#' @return A tibble with `bin`, `n`, `predicted`, `observed`, `lower` and
#'   `upper` (95% Wilson interval for the observed rate).
#' @export
calibration_bins <- function(preds, bins = 10) {
  y <- as.integer(preds$default_next_month == "yes")
  bin <- dplyr::ntile(preds$.pred_yes, bins)
  out <- dplyr::summarise(
    dplyr::group_by(tibble::tibble(bin = bin, p = preds$.pred_yes, y = y), .data$bin),
    n = dplyr::n(), predicted = mean(.data$p), observed = mean(.data$y), .groups = "drop"
  )
  z <- 1.96
  centre <- (out$observed + z^2 / (2 * out$n)) / (1 + z^2 / out$n)
  spread <- sqrt(out$observed * (1 - out$observed) / out$n + z^2 / (4 * out$n^2))
  half <- z * spread / (1 + z^2 / out$n)
  out$lower <- pmax(0, centre - half)
  out$upper <- pmin(1, centre + half)
  out
}

pct_axis <- function(title, range = c(0, 1)) {
  list(title = title, tickformat = ".0%", range = range)
}

#' ROC curve as a plotly chart
#'
#' @param curves Output of [performance_curves()].
#' @param dark Dark mode.
#'
#' @return A plotly object.
#' @export
plot_roc_plotly <- function(curves, dark = FALSE) {
  pal <- credit_palette()
  d <- curves$roc
  plotly::plot_ly(
    d,
    x = ~fpr, y = ~tpr, type = "scatter", mode = "lines",
    line = list(color = pal$accent, width = 2.5),
    name = sprintf("Model (AUC %.3f)", curves$roc_auc),
    text = ~ sprintf(
      "Threshold %.2f<br>True positive rate %.1f%%<br>False positive rate %.1f%%",
      threshold, 100 * tpr, 100 * fpr
    ),
    hoverinfo = "text"
  ) |>
    plotly::add_lines(
      x = c(0, 1), y = c(0, 1), name = "Random guess", inherit = FALSE,
      line = list(color = pal$neutral, dash = "dash", width = 1.5), hoverinfo = "skip"
    ) |>
    plotly_theme(
      dark,
      xaxis = pct_axis("False positive rate (false alarms / non-defaulters)"),
      yaxis = pct_axis("True positive rate (recall)")
    )
}

#' Precision-recall curve as a plotly chart
#'
#' @inheritParams plot_roc_plotly
#'
#' @return A plotly object.
#' @export
plot_pr_plotly <- function(curves, dark = FALSE) {
  pal <- credit_palette()
  d <- curves$pr
  plotly::plot_ly(
    d,
    x = ~recall, y = ~precision, type = "scatter", mode = "lines",
    line = list(color = pal$accent, width = 2.5),
    name = sprintf("Model (AUC %.3f)", curves$pr_auc),
    text = ~ sprintf(
      "Threshold %.2f<br>Recall %.1f%%<br>Precision %.1f%%",
      threshold, 100 * recall, 100 * precision
    ),
    hoverinfo = "text"
  ) |>
    plotly::add_lines(
      x = c(0, 1), y = rep(curves$base_rate, 2), inherit = FALSE,
      name = sprintf("Default rate (%.1f%%)", 100 * curves$base_rate),
      line = list(color = pal$neutral, dash = "dash", width = 1.5), hoverinfo = "skip"
    ) |>
    plotly_theme(
      dark,
      xaxis = pct_axis("Recall (share of defaulters caught)"),
      yaxis = pct_axis("Precision (share of flags that default)")
    )
}

#' Calibration plot as a plotly chart
#'
#' @param bins Output of [calibration_bins()].
#' @param dark Dark mode.
#'
#' @return A plotly object.
#' @export
plot_calibration_plotly <- function(bins, dark = FALSE) {
  pal <- credit_palette()
  top <- max(c(bins$upper, bins$predicted), na.rm = TRUE)
  lim <- c(0, min(1, ceiling(top * 10) / 10 + 0.05))
  plotly::plot_ly(
    bins,
    x = ~predicted, y = ~observed, type = "scatter", mode = "lines+markers",
    line = list(color = pal$accent, width = 2.5),
    marker = list(color = pal$accent, size = 9),
    error_y = ~ list(
      type = "data", symmetric = FALSE, array = upper - observed,
      arrayminus = observed - lower, color = pal$neutral
    ),
    name = "Model",
    text = ~ sprintf(
      "Bin %d (%s clients)<br>Predicted %.1f%%<br>Observed %.1f%%",
      bin, format(n, big.mark = ","), 100 * predicted, 100 * observed
    ),
    hoverinfo = "text"
  ) |>
    plotly::add_lines(
      x = lim, y = lim, name = "Perfect calibration", inherit = FALSE,
      line = list(color = pal$neutral, dash = "dash", width = 1.5), hoverinfo = "skip"
    ) |>
    plotly_theme(
      dark,
      xaxis = pct_axis("Mean predicted probability of default", lim),
      yaxis = pct_axis("Observed default rate", lim)
    )
}

#' Expected cost by threshold as a plotly chart
#'
#' @param curve Output of [cost_curve()].
#' @param recommended Recommended threshold (cheapest).
#' @param chosen Currently selected threshold.
#' @param dark Dark mode.
#'
#' @return A plotly object.
#' @export
plot_cost_plotly <- function(curve, recommended, chosen, dark = FALSE) {
  pal <- credit_palette()
  ymax <- max(curve$cost) * 1.05
  vline <- function(x, colour, dash) {
    list(
      type = "line", x0 = x, x1 = x, y0 = 0, y1 = ymax, xref = "x", yref = "y",
      line = list(color = colour, dash = dash, width = 1.5)
    )
  }
  plotly::plot_ly(
    curve,
    x = ~threshold, y = ~cost, type = "scatter", mode = "lines",
    line = list(color = pal$accent, width = 2.5), name = "Expected cost",
    text = ~ sprintf(
      "Threshold %.2f<br>Cost per client %.3f<br>Recall %.1f%%<br>Flagged %.1f%%",
      threshold, cost, 100 * recall, 100 * flagged_rate
    ),
    hoverinfo = "text"
  ) |>
    plotly_theme(
      dark,
      xaxis = list(title = "Decision threshold", range = c(0, 1)),
      yaxis = list(title = "Expected cost per client (false alarm = 1)", range = c(0, ymax)),
      shapes = list(vline(recommended, pal$yes, "dash"), vline(chosen, pal$neutral, "dot")),
      annotations = list(
        list(
          x = recommended, y = ymax, text = sprintf("recommended %.2f", recommended),
          showarrow = FALSE, xanchor = "left", yanchor = "top", font = list(size = 12)
        )
      ),
      showlegend = FALSE
    )
}

#' Default rate by segment as a plotly bar chart
#'
#' @param rates Output of [default_rate_by()].
#' @param segment_label Axis title.
#' @param overall Overall default rate, drawn as a dashed line.
#' @param dark Dark mode.
#'
#' @return A plotly object.
#' @export
plot_segment_plotly <- function(rates, segment_label, overall, dark = FALSE) {
  pal <- credit_palette()
  rates$segment <- factor(as.character(rates$segment), levels = as.character(rates$segment))
  n_seg <- nrow(rates)
  plotly::plot_ly(
    rates,
    x = ~segment, y = ~default_rate, type = "bar",
    marker = list(color = pal$yes),
    text = ~ fmt_pct(default_rate, 0), textposition = "outside",
    hovertext = ~ sprintf(
      "%s<br>Default rate %.1f%%<br>%s clients, %s defaults",
      segment, 100 * default_rate, format(n, big.mark = ","), format(defaults, big.mark = ",")
    ),
    hoverinfo = "text", name = "Default rate"
  ) |>
    plotly_theme(
      dark,
      xaxis = list(title = segment_label, type = "category"),
      yaxis = list(
        title = "Default rate", tickformat = ".0%",
        range = c(0, min(1, max(rates$default_rate) * 1.2 + 0.02))
      ),
      shapes = list(list(
        type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = overall, y1 = overall,
        line = list(color = pal$neutral, dash = "dash", width = 1.5)
      )),
      annotations = list(list(
        xref = "paper", x = 1, y = overall, text = sprintf("overall %.1f%%", 100 * overall),
        showarrow = FALSE, xanchor = "right", yanchor = "bottom", font = list(size = 12)
      )),
      bargap = if (n_seg <= 3) 0.6 else 0.35,
      showlegend = FALSE
    )
}

#' Light or dark colours for ggplot output in the app
#'
#' Transparent backgrounds (the card colour shows through) and text and grid
#' colours that suit the mode. Added on top of [theme_credit()].
#'
#' @param dark Logical, dark mode on.
#'
#' @return A ggplot2 theme.
#' @export
theme_mode <- function(dark = FALSE) {
  fg <- if (isTRUE(dark)) "#e6e6e6" else "#191919"
  muted <- if (isTRUE(dark)) "#b3b3b3" else "#555555"
  grid <- if (isTRUE(dark)) "#3a3a3a" else "#e6e6e6"
  clear <- ggplot2::element_rect(fill = "transparent", colour = NA)
  ggplot2::theme(
    text = ggplot2::element_text(colour = fg),
    axis.text = ggplot2::element_text(colour = muted),
    plot.caption = ggplot2::element_text(colour = muted),
    panel.grid.major = ggplot2::element_line(colour = grid),
    plot.background = clear,
    panel.background = clear,
    legend.background = clear,
    legend.key = clear
  )
}
