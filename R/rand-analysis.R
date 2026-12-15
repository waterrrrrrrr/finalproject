# Helpers for preparing and summarizing the bundled RAND firearm-law entries.

rand_region_levels <- function() {
  c("Northeast", "Midwest", "South", "West")
}

rand_state_region <- function(state) {
  idx <- match(as.character(state), datasets::state.name)
  region <- unname(as.character(datasets::state.region[idx]))
  region[region == "North Central"] <- "Midwest"
  factor(region, levels = rand_region_levels())
}

rand_prepare_data <- function(data, year_min = 2000L, year_max = 2024L) {
  stopifnot(is.data.frame(data))
  required <- c("Law.ID", "State", "Effective.Date.Year", "Effect", "Law.Class")
  missing_columns <- setdiff(required, names(data))
  if (length(missing_columns)) {
    stop("Missing required columns: ", paste(missing_columns, collapse = ", "))
  }

  state <- as.character(data$State)
  year <- suppressWarnings(as.integer(as.character(data$Effective.Date.Year)))
  effect <- as.character(data$Effect)
  law_class <- as.character(data$Law.Class)
  exact_duplicate <- duplicated(data) | duplicated(data, fromLast = TRUE)
  valid_state <- !is.na(state) & state %in% datasets::state.name
  valid_year <- !is.na(year) & year >= year_min & year <= year_max
  valid_effect <- !is.na(effect) & effect %in% c("Restrictive", "Permissive")
  valid_class <- !is.na(law_class) & nzchar(trimws(law_class))
  valid_id <- !is.na(data$Law.ID) & nzchar(trimws(as.character(data$Law.ID)))

  # Staged exclusions are mutually exclusive and preserve the reason for each
  # removed row. Exact duplicates are audited but are not silently discarded.
  remaining <- rep(TRUE, nrow(data))
  flow <- list()
  add_stage <- function(stage, eligible) {
    before <- sum(remaining)
    keep <- remaining & eligible
    flow[[length(flow) + 1L]] <<- data.frame(
      stage = stage, records_before = before, excluded_at_stage = before - sum(keep),
      records_retained = sum(keep), stringsAsFactors = FALSE
    )
    remaining <<- keep
  }
  flow[[1L]] <- data.frame(stage = "Source records", records_before = nrow(data),
                           excluded_at_stage = 0L, records_retained = nrow(data))
  add_stage("Valid 50-state records (D.C. and other values excluded)", valid_state)
  add_stage(paste0("Effective year ", year_min, "\u2013", year_max), valid_year)
  add_stage("Valid Restrictive or Permissive effect", valid_effect)
  add_stage("Nonmissing law class", valid_class)
  add_stage("Nonmissing legislative identifier", valid_id)

  out <- data[remaining, , drop = FALSE]
  out$State <- factor(as.character(out$State), levels = datasets::state.name)
  out$Region <- rand_state_region(out$State)
  out$EffectiveYear <- as.integer(as.character(out$Effective.Date.Year))
  out$Effect <- factor(as.character(out$Effect), levels = c("Permissive", "Restrictive"))
  out$Restrictive <- as.integer(out$Effect == "Restrictive")
  out$Period <- cut(
    out$EffectiveYear,
    breaks = seq(year_min, year_max + 1L, by = 5L),
    right = FALSE, include.lowest = TRUE,
    labels = paste0(seq(year_min, year_max - 4L, by = 5L), "\u2013",
                    seq(year_min + 4L, year_max, by = 5L)),
    ordered_result = TRUE
  )
  law_levels <- sort(unique(as.character(out$Law.Class)))
  out$LawClass <- factor(as.character(out$Law.Class), levels = law_levels)
  if (anyNA(out$Region) || anyNA(out$Period) || anyNA(out$Restrictive)) {
    stop("Prepared records contain an unmapped state, period, or effect.")
  }

  flow <- do.call(rbind, flow)
  flow$records_retained <- as.integer(flow$records_retained)
  flow$records_before <- as.integer(flow$records_before)
  flow$excluded_at_stage <- as.integer(flow$excluded_at_stage)
  list(data = out, flow = flow,
       audit = list(source_rows = nrow(data), source_columns = names(data),
                    exact_duplicate_rows = sum(duplicated(data)),
                    rows_in_exact_duplicate_groups = sum(exact_duplicate),
                    repeated_law_id_rows = sum(duplicated(data$Law.ID)),
                    repeated_law_ids = length(unique(data$Law.ID[duplicated(data$Law.ID)])),
                    states_in_source = sort(unique(state)),
                    source_year_range = range(year, na.rm = TRUE),
                    missing_state_rows = sum(is.na(data$State)),
                    out_of_scope_state_rows = sum(!is.na(state) & !state %in% datasets::state.name),
                    missing_year_rows = sum(is.na(data$Effective.Date.Year)),
                    invalid_year_format_rows = sum(is.na(year) & !is.na(data$Effective.Date.Year)),
                    invalid_state_rows = sum(!valid_state),
                    invalid_year_rows = sum(!valid_year),
                    invalid_effect_rows = sum(!valid_effect),
                    invalid_class_rows = sum(!valid_class),
                    missing_law_id_rows = sum(!valid_id)))
}

rand_entry_summary <- function(data, group_vars = character(), complete = FALSE) {
  if (!all(c("Effect", "Restrictive") %in% names(data))) {
    stop("Prepared data must contain Effect and Restrictive columns.")
  }
  if (!all(group_vars %in% names(data))) {
    stop("Unknown grouping columns: ", paste(setdiff(group_vars, names(data)), collapse = ", "))
  }

  if (!length(group_vars)) {
    groups <- data.frame(.one_group = 1L)[1L, , drop = FALSE]
  } else if (complete) {
    values <- lapply(data[group_vars], function(x) {
      if (is.factor(x)) levels(x) else sort(unique(x[!is.na(x)]))
    })
    groups <- expand.grid(values, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
    names(groups) <- group_vars
  } else {
    groups <- unique(data[group_vars])
    groups <- groups[do.call(order, groups), , drop = FALSE]
    rownames(groups) <- NULL
  }

  rows <- lapply(seq_len(nrow(groups)), function(i) {
    if (!length(group_vars)) {
      take <- rep(TRUE, nrow(data))
    } else {
      take <- Reduce(`&`, lapply(group_vars, function(v) {
        value <- groups[[v]][i]
        if (is.factor(data[[v]])) as.character(data[[v]]) == as.character(value)
        else data[[v]] == value
      }))
    }
    n <- sum(take)
    restrictive <- sum(data$Restrictive[take] == 1L)
    permissive <- sum(data$Restrictive[take] == 0L)
    data.frame(total_entries = n, restrictive_entries = restrictive,
               permissive_entries = permissive,
               restrictive_proportion = if (n) restrictive / n else NA_real_,
               permissive_proportion = if (n) permissive / n else NA_real_)
  })
  result <- cbind(groups, do.call(rbind, rows))
  if (!length(group_vars)) result$.one_group <- NULL
  result
}

rand_region_period_heatmap_data <- function(data, small_cell_n = 20L) {
  out <- rand_entry_summary(data, c("Region", "Period"), complete = TRUE)
  out$restrictive_percent <- ifelse(out$total_entries > 0,
                                    100 * out$restrictive_proportion, NA_real_)
  out$no_records <- out$total_entries == 0L
  out$small_denominator <- out$total_entries > 0L & out$total_entries < small_cell_n
  out$cell_label <- ifelse(out$no_records, "No records",
    paste0(round(out$restrictive_percent), "%\nN=", out$total_entries,
           ifelse(out$small_denominator, "*", "")))
  out$hover_text <- ifelse(out$no_records,
    paste0("Region: ", out$Region, "<br>Period: ", out$Period,
           "<br>No eligible legislative entries"),
    paste0("Region: ", out$Region, "<br>Period: ", out$Period,
           "<br>Restrictive entries: ", out$restrictive_entries,
           "<br>Permissive entries: ", out$permissive_entries,
           "<br>Total eligible entries: ", out$total_entries,
           "<br>Restrictive percentage: ", sprintf("%.1f%%", out$restrictive_percent),
           ifelse(out$small_denominator, paste0("<br>Small denominator (N < ", small_cell_n, ")"), "")))
  out
}

rand_heatmap_text_colour <- function(percent) {
  palette <- c("#F4F1DE", "#DCE8D8", "#B7D5C2", "#82B29A", "#56866E")
  vapply(percent, function(value) {
    if (is.na(value)) return("#3C405B")
    rgb <- grDevices::colorRamp(palette)(max(0, min(100, value)) / 100) / 255
    linear <- ifelse(rgb <= 0.04045, rgb / 12.92, ((rgb + 0.055) / 1.055)^2.4)
    luminance <- sum(linear * c(0.2126, 0.7152, 0.0722))
    if (luminance < 0.23) "#FFFFFF" else "#252525"
  }, character(1))
}

rand_region_effect_data <- function(data) {
  if (!all(c("Region", "Effect") %in% names(data))) {
    stop("Data must contain Region and Effect columns.")
  }
  regions <- rand_region_levels()
  effects <- c("Permissive", "Restrictive")
  counts <- as.data.frame(table(
    Region = factor(as.character(data$Region), levels = regions),
    Effect = factor(as.character(data$Effect), levels = effects)
  ), stringsAsFactors = FALSE)
  names(counts)[3L] <- "N"
  counts$Region <- factor(counts$Region, levels = regions)
  counts$Effect <- factor(counts$Effect, levels = effects)
  totals <- stats::aggregate(N ~ Region, counts, sum)
  counts$total_entries <- totals$N[match(as.character(counts$Region), as.character(totals$Region))]
  counts$share <- ifelse(counts$total_entries > 0, counts$N / counts$total_entries, NA_real_)
  counts$share_label <- ifelse(counts$N > 0, sprintf("%.1f%%", 100 * counts$share), "")
  counts
}

rand_region_composition_plot <- function(data) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("The ggplot2 package is required to create plots.")
  }
  composition <- rand_region_effect_data(data)
  region_totals <- unique(composition[c("Region", "total_entries")])
  effect_colors <- c(Permissive = "#DF7A5E", Restrictive = "#82B29A")
  ggplot2::ggplot(composition, ggplot2::aes(Region, share, fill = Effect)) +
    ggplot2::geom_col(color = "white", width = .72) +
    ggplot2::geom_text(ggplot2::aes(label = share_label),
      position = ggplot2::position_stack(vjust = .5), color = "#252525", size = 3.2) +
    ggplot2::geom_text(data = region_totals,
      ggplot2::aes(x = Region, y = 1.045, label = paste0("N = ", total_entries)),
      inherit.aes = FALSE, color = "#252525", size = 3.2) +
    ggplot2::scale_fill_manual(values = effect_colors, drop = FALSE) +
    ggplot2::scale_y_continuous(breaks = seq(0, 1, .25),
      labels = function(x) paste0(round(100 * x), "%"),
      expand = ggplot2::expansion(mult = c(0, .12))) +
    ggplot2::coord_cartesian(ylim = c(0, 1.12), clip = "off") +
    ggplot2::labs(x = NULL, y = "Share of eligible entries", fill = "RAND-coded effect") +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      text = ggplot2::element_text(color = "#252525"),
      axis.text = ggplot2::element_text(color = "#252525"),
      panel.background = ggplot2::element_rect(fill = "white", colour = NA),
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      legend.background = ggplot2::element_rect(fill = "white", colour = NA),
      panel.grid.major = ggplot2::element_line(color = "#E5E5E5", linewidth = .35),
      panel.grid.minor = ggplot2::element_line(color = "#F0F0F0", linewidth = .25),
      plot.margin = ggplot2::margin(8, 14, 8, 8)
    )
}

rand_model_effect_plot <- function(data, model_colors,
                                  region_levels = c("West", "South", "Northeast"),
                                  state_inference = "State-clustered HC1",
                                  model_inference = "Model-based Wald") {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("The ggplot2 package is required to create plots.")
  }
  required <- c("odds_ratio", "or_ci_low", "or_ci_high", "Region",
                "model_label", "Inference")
  if (!all(required %in% names(data))) {
    stop("Data must contain: ", paste(required, collapse = ", "))
  }
  model_order <- names(model_colors)
  if (length(model_order) != 4L || anyDuplicated(model_order)) {
    stop("model_colors must name the four models in display order.")
  }
  if (!all(as.character(data$model_label) %in% model_order) ||
      !all(as.character(data$Region) %in% region_levels) ||
      !all(as.character(data$Inference) %in% c(state_inference, model_inference))) {
    stop("Plot data contains an unknown model, region, or inference label.")
  }

  out <- data
  out$model_label <- factor(as.character(out$model_label), levels = model_order)
  out$Region <- factor(as.character(out$Region), levels = region_levels)
  model_offset <- (match(as.character(out$model_label), model_order) -
                     (length(model_order) + 1) / 2) * .18
  out$plot_y <- match(as.character(out$Region), region_levels) + model_offset

  shared_aes <- ggplot2::aes(
    x = odds_ratio, y = plot_y, color = model_label,
    shape = Inference, group = model_label
  )
  ggplot2::ggplot(out, shared_aes) +
    ggplot2::geom_vline(xintercept = 1, linetype = 2, color = "grey55") +
    ggplot2::geom_errorbar(
      ggplot2::aes(xmin = or_ci_low, xmax = or_ci_high, linetype = Inference),
      orientation = "y", position = "identity", width = .18, linewidth = .8
    ) +
    ggplot2::geom_point(position = "identity", size = 2.2) +
    ggplot2::scale_x_log10() +
    ggplot2::scale_y_continuous(
      breaks = seq_along(region_levels), labels = region_levels,
      limits = c(.5, length(region_levels) + .5),
      expand = ggplot2::expansion(mult = 0)
    ) +
    ggplot2::scale_color_manual(values = model_colors, breaks = model_order) +
    ggplot2::scale_shape_manual(values = stats::setNames(c(16, 17),
      c(state_inference, model_inference))) +
    ggplot2::scale_linetype_manual(
      values = stats::setNames(c("solid", "22"), c(state_inference, model_inference)),
      guide = "none"
    ) +
    ggplot2::guides(
      color = ggplot2::guide_legend(nrow = 2, byrow = TRUE),
      shape = ggplot2::guide_legend(nrow = 1)
    ) +
    ggplot2::labs(
      x = "Odds ratio relative to Midwest (log scale)", y = NULL,
      color = "Model", shape = "Uncertainty"
    ) +
    ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(
      text = ggplot2::element_text(color = "#252525"),
      axis.text = ggplot2::element_text(color = "#252525"),
      panel.background = ggplot2::element_rect(fill = "white", colour = NA),
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      legend.background = ggplot2::element_rect(fill = "white", colour = NA),
      panel.grid.major = ggplot2::element_line(color = "#E5E5E5", linewidth = .35),
      panel.grid.minor = ggplot2::element_line(color = "#F0F0F0", linewidth = .25),
      legend.position = "bottom", legend.box = "vertical",
      legend.text = ggplot2::element_text(size = 8.5)
    )
}

rand_region_period_heatmap_plot <- function(data, small_cell_n = 20L) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("The ggplot2 package is required to create plots.")
  }
  heat <- rand_region_period_heatmap_data(data, small_cell_n = small_cell_n)
  heat$Region <- factor(as.character(heat$Region), levels = rev(rand_region_levels()))
  periods <- c("2000\u20132004", "2005\u20132009", "2010\u20132014",
               "2015\u20132019", "2020\u20132024")
  heat$Period <- factor(as.character(heat$Period), levels = periods)
  heat$label_colour <- rand_heatmap_text_colour(heat$restrictive_percent)
  heat$percent_label <- ifelse(heat$no_records, "No records",
    paste0(round(heat$restrictive_percent), "%"))
  heat$count_label <- ifelse(heat$no_records, "",
    paste0("N=", heat$total_entries, ifelse(heat$small_denominator, "*", "")))
  ggplot2::ggplot(heat, ggplot2::aes(Period, Region, fill = restrictive_percent)) +
    ggplot2::geom_tile(color = "white", linewidth = .5) +
    ggplot2::geom_text(ggplot2::aes(label = percent_label, color = label_colour),
      position = ggplot2::position_nudge(y = .13), size = 3.4, fontface = "bold") +
    ggplot2::geom_text(ggplot2::aes(label = count_label, color = label_colour),
      position = ggplot2::position_nudge(y = -.16), size = 2.7, na.rm = TRUE) +
    ggplot2::scale_color_identity() +
    ggplot2::scale_fill_gradientn(
      colours = c("#F4F1DE", "#DCE8D8", "#B7D5C2", "#82B29A", "#56866E"),
      limits = c(0, 100), breaks = seq(0, 100, 20), na.value = "#E4E4E4",
      name = "Restrictive entries (%)"
    ) +
    ggplot2::labs(x = "Effective-year period", y = NULL,
      caption = "Cell labels show the restrictive percentage and entry count; * denotes N < 20.") +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      text = ggplot2::element_text(color = "#252525"),
      axis.text = ggplot2::element_text(color = "#252525"),
      panel.background = ggplot2::element_rect(fill = "white", colour = NA),
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      legend.background = ggplot2::element_rect(fill = "white", colour = NA),
      panel.grid = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(angle = 20, hjust = 1),
      plot.margin = ggplot2::margin(8, 8, 8, 8)
    )
}

rand_plotly_region_period_heatmap <- function(data, small_cell_n = 20L) {
  if (!requireNamespace("plotly", quietly = TRUE)) {
    stop("The plotly package is required to create interactive plots.")
  }
  regions <- rand_region_levels()
  periods <- c("2000\u20132004", "2005\u20132009", "2010\u20132014",
               "2015\u20132019", "2020\u20132024")
  cells <- rand_region_period_heatmap_data(data, small_cell_n = small_cell_n)
  z <- matrix(NA_real_, nrow = length(regions), ncol = length(periods),
              dimnames = list(regions, periods))
  hover <- matrix("", nrow = length(regions), ncol = length(periods),
                  dimnames = list(regions, periods))
  labels <- matrix("No records", nrow = length(regions), ncol = length(periods),
                   dimnames = list(regions, periods))
  for (i in seq_len(nrow(cells))) {
    region <- as.character(cells$Region[i])
    period <- as.character(cells$Period[i])
    if (!region %in% regions || !period %in% periods) next
    if (!cells$no_records[i]) z[region, period] <- cells$restrictive_proportion[i]
    hover[region, period] <- cells$hover_text[i]
    labels[region, period] <- if (cells$no_records[i]) "No records" else
      paste0("<b>", round(cells$restrictive_percent[i]), "%</b><br>",
             "<span style='font-size:10px'>N=", cells$total_entries[i],
             if (cells$small_denominator[i]) "*" else "", "</span>")
  }
  heat_colors <- c("#F4F1DE", "#DCE8D8", "#B7D5C2", "#82B29A", "#56866E")
  colorscale <- lapply(seq_along(heat_colors), function(i) {
    list((i - 1) / (length(heat_colors) - 1), heat_colors[[i]])
  })
  annotations <- unlist(lapply(seq_along(regions), function(i) {
    lapply(seq_along(periods), function(j) {
      value <- cells$restrictive_percent[
        as.character(cells$Region) == regions[i] & as.character(cells$Period) == periods[j]
      ][1L]
      list(x = periods[j], y = i, text = labels[i, j], showarrow = FALSE,
           xref = "x", yref = "y", captureevents = FALSE,
           font = list(size = 13, color = rand_heatmap_text_colour(value)))
    })
  }), recursive = FALSE)

  widget <- plotly::plot_ly(
    x = periods, y = seq_along(regions), z = unname(z),
    text = unname(hover), type = "heatmap", colorscale = colorscale,
    zmin = 0, zmax = 1, hoverongaps = FALSE,
    hovertemplate = "%{text}<extra></extra>",
    colorbar = list(title = "Restrictive share", tickmode = "array",
                    tickvals = seq(0, 1, .2),
                    ticktext = paste0(seq(0, 100, 20), "%"))
  )
  plotly::layout(widget,
    xaxis = list(title = "Effective-year period", categoryorder = "array",
                 categoryarray = periods, tickangle = -25, showgrid = FALSE,
                 zeroline = FALSE),
    yaxis = list(title = "", tickmode = "array", tickvals = seq_along(regions),
                 ticktext = regions, autorange = "reversed", showgrid = FALSE,
                 zeroline = FALSE),
    annotations = annotations, hovermode = "closest",
    plot_bgcolor = "white", paper_bgcolor = "white",
    margin = list(l = 105, r = 25, t = 20, b = 85)
  )
}

rand_prepare_regression_data <- function(data) {
  required <- c("State", "Region", "EffectiveYear", "Period", "LawClass", "Restrictive")
  missing_columns <- setdiff(required, names(data))
  if (length(missing_columns)) {
    stop("Missing required columns: ", paste(missing_columns, collapse = ", "))
  }
  out <- data
  out$Region <- stats::relevel(factor(as.character(out$Region), levels = rand_region_levels()),
                               ref = "Midwest")
  period_levels <- c("2000\u20132004", "2005\u20132009", "2010\u20132014",
                     "2015\u20132019", "2020\u20132024")
  out$Period <- stats::relevel(factor(as.character(out$Period), levels = period_levels),
                               ref = "2000\u20132004")
  out$YearCentered <- as.integer(out$EffectiveYear) - 2012L
  out
}

rand_region_association <- function(data) {
  if (!all(c("Region", "Restrictive") %in% names(data))) {
    stop("Data must contain Region and Restrictive columns.")
  }
  region <- factor(as.character(data$Region), levels = rand_region_levels())
  effect <- factor(as.integer(data$Restrictive), levels = c(0, 1),
                   labels = c("Permissive", "Restrictive"))
  counts <- table(Region = region, Effect = effect)
  proportions <- rowSums(counts[, "Restrictive", drop = FALSE]) / rowSums(counts)
  proportions[rowSums(counts) == 0] <- NA_real_
  pairs <- utils::combn(names(proportions), 2L, simplify = FALSE)
  pairwise <- do.call(rbind, lapply(pairs, function(pair) {
    data.frame(region_1 = pair[1], region_2 = pair[2],
               restrictive_difference_pp = 100 * (proportions[pair[1]] - proportions[pair[2]]),
               stringsAsFactors = FALSE)
  }))
  active_counts <- counts[rowSums(counts) > 0, colSums(counts) > 0, drop = FALSE]
  test <- if (nrow(active_counts) > 1L && ncol(active_counts) > 1L) {
    suppressWarnings(stats::chisq.test(active_counts, correct = FALSE))
  } else NULL
  n <- sum(active_counts)
  cramer_v <- if (!is.null(test) && n && min(dim(active_counts) - 1L) > 0) {
    sqrt(unname(test$statistic) / (n * min(dim(active_counts) - 1L)))
  } else NA_real_
  list(counts = counts,
       region_proportions = data.frame(Region = names(proportions), entries = rowSums(counts),
                                       restrictive_proportion = as.numeric(proportions),
                                       stringsAsFactors = FALSE),
       pairwise_differences = pairwise,
       cramer_v = cramer_v,
       pearson_chisq = if (is.null(test)) NA_real_ else unname(test$statistic),
       pearson_df = if (is.null(test)) NA_real_ else unname(test$parameter),
       pearson_p = if (is.null(test)) NA_real_ else unname(test$p.value))
}

rand_weighted_region_summary <- function(data) {
  if (!all(c("State", "Region", "Restrictive") %in% names(data))) {
    stop("Data must contain State, Region, and Restrictive columns.")
  }
  regions <- rand_region_levels()
  rows <- lapply(regions, function(region) {
    x <- data[as.character(data$Region) == region, , drop = FALSE]
    state_rates <- if (nrow(x)) vapply(split(x$Restrictive, as.character(x$State)), mean, numeric(1)) else numeric()
    n <- nrow(x)
    entry_rate <- if (n) mean(x$Restrictive) else NA_real_
    state_rate <- if (length(state_rates)) mean(state_rates) else NA_real_
    data.frame(Region = region, eligible_states = length(state_rates), total_entries = n,
               entry_weighted_proportion = entry_rate,
               state_weighted_proportion = state_rate,
               difference_pp = 100 * (state_rate - entry_rate),
               state_minimum = if (length(state_rates)) min(state_rates) else NA_real_,
               state_median = if (length(state_rates)) stats::median(state_rates) else NA_real_,
               state_maximum = if (length(state_rates)) max(state_rates) else NA_real_,
               stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

rand_leave_one_state_out <- function(data) {
  if (!all(c("State", "Region", "Restrictive") %in% names(data))) {
    stop("Data must contain State, Region, and Restrictive columns.")
  }
  states <- if (is.factor(data$State)) levels(data$State) else sort(unique(as.character(data$State)))
  full <- rand_weighted_region_summary(data)
  full_rates <- stats::setNames(full$entry_weighted_proportion, full$Region)
  rows <- lapply(states, function(state) {
    in_state <- as.character(data$State) == state
    state_rows <- data[in_state, , drop = FALSE]
    region <- if (nrow(state_rows)) as.character(state_rows$Region[1]) else as.character(rand_state_region(state))
    region_rows <- data[as.character(data$Region) == region & !in_state, , drop = FALSE]
    original <- unname(full_rates[region])
    excluded_n <- nrow(state_rows)
    excluded_rate <- if (excluded_n) mean(state_rows$Restrictive) else NA_real_
    remaining_n <- nrow(region_rows)
    leave_one_out <- if (remaining_n) mean(region_rows$Restrictive) else NA_real_
    data.frame(State = state, Region = region, excluded_entries = excluded_n,
               excluded_restrictive_entries = if (excluded_n) sum(state_rows$Restrictive) else 0L,
               excluded_state_proportion = excluded_rate,
               original_region_proportion = original,
               remaining_entries = remaining_n,
               leave_one_out_proportion = leave_one_out,
               change_pp = 100 * (leave_one_out - original),
               absolute_change_pp = abs(100 * (leave_one_out - original)),
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  baseline_order <- names(sort(full_rates, decreasing = TRUE, na.last = NA))
  out$ranking_changed <- vapply(seq_len(nrow(out)), function(i) {
    rates <- full_rates
    rates[out$Region[i]] <- out$leave_one_out_proportion[i]
    if (anyNA(rates)) return(NA)
    !identical(names(sort(rates, decreasing = TRUE)), baseline_order)
  }, logical(1))
  out
}

rand_leave_one_state_summary <- function(data, loo = rand_leave_one_state_out(data)) {
  regions <- rand_region_levels()
  rows <- lapply(regions, function(region) {
    x <- loo[loo$Region == region & is.finite(loo$change_pp), , drop = FALSE]
    changed <- loo[loo$Region == region & loo$ranking_changed %in% TRUE, , drop = FALSE]
    if (!nrow(x)) {
      return(data.frame(Region = region, loo_minimum = NA_real_, loo_maximum = NA_real_,
                        most_influential_state = NA_character_, max_absolute_change_pp = NA_real_,
                        ranking_changed_any_state = nrow(changed) > 0L,
                        ranking_change_states = paste(changed$State, collapse = "; "),
                        stringsAsFactors = FALSE))
    }
    most <- x[which.max(x$absolute_change_pp), , drop = FALSE]
    data.frame(Region = region, loo_minimum = min(x$leave_one_out_proportion),
               loo_maximum = max(x$leave_one_out_proportion),
               most_influential_state = most$State,
               max_absolute_change_pp = most$absolute_change_pp,
               ranking_changed_any_state = nrow(changed) > 0L,
               ranking_change_states = paste(changed$State, collapse = "; "),
               stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

rand_loo_range_plot <- function(weighted, loo_summary) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("The ggplot2 package is required to create plots.")
  }
  required_weighted <- c("Region", "entry_weighted_proportion")
  required_loo <- c("Region", "loo_minimum", "loo_maximum")
  if (!all(required_weighted %in% names(weighted)) || !all(required_loo %in% names(loo_summary))) {
    stop("Weighted and leave-one-state-out summaries must contain their region and proportion columns.")
  }
  out <- merge(weighted[required_weighted], loo_summary[required_loo], by = "Region", sort = FALSE)
  regions <- rand_region_levels()
  out$Region <- factor(as.character(out$Region), levels = regions)
  out$y <- length(regions) - match(as.character(out$Region), regions) + 1L
  out$full_label <- sprintf("Full %.1f%%", 100 * out$entry_weighted_proportion)
  out$range_label <- sprintf("%.1f-%.1f%%", 100 * out$loo_minimum, 100 * out$loo_maximum)
  ggplot2::ggplot(out) +
    ggplot2::geom_segment(ggplot2::aes(x = loo_minimum, xend = loo_maximum, y = y, yend = y),
                          linewidth = 2.2, lineend = "round", color = "#82B29A") +
    ggplot2::geom_point(ggplot2::aes(x = entry_weighted_proportion, y = y),
                         color = "#3C405B", size = 3.2) +
    ggplot2::geom_text(ggplot2::aes(x = entry_weighted_proportion, y = y + .19, label = full_label),
                       color = "#3C405B", size = 3, vjust = 0) +
    ggplot2::geom_text(ggplot2::aes(x = (loo_minimum + loo_maximum) / 2,
                                    y = y - .19, label = range_label),
                       color = "#252525", size = 3, vjust = 1) +
    ggplot2::scale_x_continuous(breaks = seq(.4, 1, .1),
      labels = function(x) paste0(round(100 * x), "%"), limits = c(.4, 1),
      expand = ggplot2::expansion(mult = c(0, .02))) +
    ggplot2::scale_y_continuous(breaks = rev(seq_along(regions)), labels = regions,
      limits = c(.5, length(regions) + .5), expand = ggplot2::expansion(mult = 0)) +
    ggplot2::labs(x = "Restrictive-entry percentage", y = NULL,
      subtitle = "Point = full-sample share; segment = range across one-state exclusions") +
    ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(
      text = ggplot2::element_text(color = "#252525"),
      axis.text = ggplot2::element_text(color = "#252525"),
      panel.background = ggplot2::element_rect(fill = "white", colour = NA),
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      plot.margin = ggplot2::margin(8, 12, 8, 8)
    )
}
