# Reusable Phase 1A helpers for the NHANES participation analysis.

nhanes_required_participation_vars <- function() {
  c("Age", "Sex", "Race1", "SurveyYr", "PhysActive", "Pulse", "BMI")
}

nhanes_canonical <- function(x) {
  out <- as.character(x)
  out[is.na(out)] <- "<NA>"
  out
}

# Check whether values are constant within ID. Missingness is treated as a
# value, so NA plus a valid value is reported as inconsistent.
nhanes_id_consistency <- function(data, vars, id_col = "ID",
                                  duplicate_only = TRUE) {
  stopifnot(is.data.frame(data), id_col %in% names(data))
  missing_vars <- setdiff(vars, names(data))
  if (length(missing_vars)) {
    stop("Missing columns: ", paste(missing_vars, collapse = ", "))
  }
  ids <- data[[id_col]]
  groups <- split(seq_len(nrow(data)), ids, drop = TRUE)
  groups <- groups[!is.na(names(groups))]
  if (duplicate_only) groups <- groups[lengths(groups) > 1L]
  result <- do.call(rbind, lapply(vars, function(variable) {
    distinct <- vapply(groups, function(i) {
      length(unique(nhanes_canonical(data[[variable]][i])))
    }, integer(1))
    data.frame(
      variable = variable,
      ids_checked = length(groups),
      consistent = sum(distinct <= 1L),
      inconsistent = sum(distinct > 1L),
      stringsAsFactors = FALSE
    )
  }))
  conflicts <- lapply(vars, function(variable) {
    distinct <- vapply(groups, function(i) {
      length(unique(nhanes_canonical(data[[variable]][i])))
    }, integer(1))
    names(distinct)[distinct > 1L]
  })
  names(conflicts) <- vars
  attr(result, "conflicts") <- conflicts
  result
}

# Classify PhysActiveDays conflicts without changing the source data.
nhanes_physactive_days_conflicts <- function(nhanes, nhanes_raw,
                                             age_min = 19, age_max = 40) {
  stopifnot(all(c("ID", "Age", "SurveyYr", "PhysActive",
                  "PhysActiveDays") %in% names(nhanes)))
  stopifnot(all(c("ID", "SurveyYr", "PhysActive",
                  "PhysActiveDays") %in% names(nhanes_raw)))
  young <- nhanes[!is.na(nhanes$Age) & nhanes$Age >= age_min &
                    nhanes$Age <= age_max, , drop = FALSE]
  ids <- split(seq_len(nrow(young)), young$ID, drop = TRUE)
  ids <- ids[!is.na(names(ids)) & lengths(ids) > 1L]
  category <- vapply(ids, function(i) {
    values <- unique(nhanes_canonical(young$PhysActiveDays[i]))
    valid <- values[values != "<NA>"]
    if (!length(valid)) "all_missing"
    else if (length(valid) == 1L && any(values == "<NA>")) "NA_and_one_valid"
    else if (length(valid) == 1L) "one_valid_only"
    else "multiple_valid"
  }, character(1))
  raw_index <- match(as.numeric(names(category)), nhanes_raw$ID)
  summary <- data.frame(
    ID = names(category),
    category = unname(category),
    SurveyYr = vapply(ids, function(i) as.character(young$SurveyYr[i][1]), character(1)),
    PhysActive = vapply(ids, function(i) paste(sort(unique(nhanes_canonical(young$PhysActive[i]))), collapse = "|"), character(1)),
    raw_PhysActiveDays = nhanes_canonical(nhanes_raw$PhysActiveDays[raw_index]),
    stringsAsFactors = FALSE
  )
  list(
    age_filtered = young,
    groups = ids,
    summary = summary,
    raw_index = raw_index,
    raw_id_unique = !anyDuplicated(nhanes_raw$ID)
  )
}

# Prepare the participation analysis without resolving PhysActiveDays.
# Deduplication is performed only after confirming that all analysis variables
# are constant within ID, so the representative row is not an arbitrary choice.
nhanes_prepare_participation <- function(nhanes, age_min = 19, age_max = 40) {
  vars <- nhanes_required_participation_vars()
  needed <- c("ID", vars)
  if (!all(needed %in% names(nhanes))) {
    stop("Missing columns: ", paste(setdiff(needed, names(nhanes)), collapse = ", "))
  }
  age_filtered <- nhanes[!is.na(nhanes$Age) & nhanes$Age >= age_min &
                           nhanes$Age <= age_max, , drop = FALSE]
  consistency <- nhanes_id_consistency(age_filtered, vars, duplicate_only = TRUE)
  conflicts <- unique(unlist(attr(consistency, "conflicts"), use.names = FALSE))
  if (length(conflicts)) {
    stop("Participation variables are inconsistent within IDs: ", paste(conflicts, collapse = ", "))
  }
  unique_id <- age_filtered[!duplicated(age_filtered$ID), , drop = FALSE]
  pulse_complete <- unique_id[!is.na(unique_id$Pulse), , drop = FALSE]
  list(
    age_filtered = age_filtered,
    unique_id = unique_id,
    pulse_complete = pulse_complete,
    consistency = consistency
  )
}

nhanes_missingness <- function(data, vars = names(data)) {
  vars <- intersect(vars, names(data))
  data.frame(
    variable = vars,
    n = vapply(data[vars], function(x) sum(is.na(x)), integer(1)),
    total = nrow(data),
    proportion = vapply(data[vars], function(x) mean(is.na(x)), numeric(1)),
    stringsAsFactors = FALSE
  )
}

nhanes_days_missing_by_group <- function(data) {
  groups <- interaction(data$SurveyYr, data$PhysActive, drop = TRUE, sep = " / ")
  pieces <- split(seq_len(nrow(data)), groups)
  do.call(rbind, lapply(names(pieces), function(g) {
    i <- pieces[[g]]
    parts <- strsplit(g, " / ", fixed = TRUE)[[1]]
    data.frame(
      SurveyYr = parts[1],
      PhysActive = parts[2],
      n = length(i),
      missing_n = sum(is.na(data$PhysActiveDays[i])),
      missing_proportion = mean(is.na(data$PhysActiveDays[i])),
      stringsAsFactors = FALSE
    )
  }))
}

nhanes_numeric_summary <- function(data, variables = c("Age", "BMI", "Pulse")) {
  pieces <- lapply(variables, function(variable) {
    x <- data[[variable]]
    data.frame(
      variable = variable,
      n = sum(!is.na(x)),
      mean = mean(x, na.rm = TRUE),
      sd = stats::sd(x, na.rm = TRUE),
      median = stats::median(x, na.rm = TRUE),
      IQR = stats::IQR(x, na.rm = TRUE),
      min = min(x, na.rm = TRUE),
      max = max(x, na.rm = TRUE),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, pieces)
}

nhanes_grouped_numeric_summary <- function(data, group = "PhysActive",
                                           variables = c("Age", "BMI", "Pulse")) {
  groups <- split(seq_len(nrow(data)), data[[group]], drop = TRUE)
  do.call(rbind, lapply(names(groups), function(level) {
    out <- nhanes_numeric_summary(data[groups[[level]], , drop = FALSE], variables)
    out[[group]] <- level
    out[, c(group, setdiff(names(out), group)), drop = FALSE]
  }))
}

nhanes_grouped_counts <- function(data, group = "PhysActive",
                                  variables = c("Sex", "Race1")) {
  pieces <- lapply(variables, function(variable) {
    tab <- table(data[[group]], data[[variable]], useNA = "ifany")
    out <- as.data.frame(tab, responseName = "n", stringsAsFactors = FALSE)
    names(out)[1:2] <- c("group_level", "level")
    out$variable <- variable
    out <- out[, c("variable", "group_level", "level", "n")]
    out
  })
  do.call(rbind, pieces)
}

nhanes_plot_theme <- function(base_size = 11) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      text = ggplot2::element_text(color = "#252525"),
      axis.text = ggplot2::element_text(color = "#252525"),
      panel.background = ggplot2::element_rect(fill = "white", colour = NA),
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      legend.background = ggplot2::element_rect(fill = "white", colour = NA),
      panel.grid.major = ggplot2::element_line(color = "#E5E5E5", linewidth = .35),
      panel.grid.minor = ggplot2::element_line(color = "#F0F0F0", linewidth = .25)
    )
}

nhanes_frequency_summary <- function(data, day_var = "PhysActiveDays") {
  required <- c("Pulse", day_var)
  missing_columns <- setdiff(required, names(data))
  if (length(missing_columns)) {
    stop("Missing required columns: ", paste(missing_columns, collapse = ", "))
  }
  do.call(rbind, lapply(1:7, function(day) {
    values <- data$Pulse[!is.na(data[[day_var]]) & data[[day_var]] == day]
    values <- values[!is.na(values)]
    n <- length(values)
    estimate <- if (n) mean(values) else NA_real_
    half_width <- if (n > 1L) {
      stats::qt(.975, df = n - 1L) * stats::sd(values) / sqrt(n)
    } else NA_real_
    data.frame(days = day, n = n, mean_pulse = estimate,
               conf_low = estimate - half_width, conf_high = estimate + half_width)
  }))
}

nhanes_plot_frequency <- function(summary_data) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("The ggplot2 package is required to create plots.")
  }
  if (!all(c("days", "n", "mean_pulse", "conf_low", "conf_high") %in% names(summary_data))) {
    stop("Frequency summary must contain days, n, mean_pulse, conf_low, and conf_high.")
  }
  labels <- function(x) {
    n <- summary_data$n[match(x, summary_data$days)]
    paste0(x, "\n(n=", n, ")")
  }
  ggplot2::ggplot(summary_data, ggplot2::aes(x = days, y = mean_pulse, group = 1)) +
    ggplot2::geom_line(na.rm = TRUE, color = "#3C405B", linewidth = .65) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = conf_low, ymax = conf_high),
                           width = .12, na.rm = TRUE, color = "#3C405B", linewidth = .55) +
    ggplot2::geom_point(color = "#3C405B", size = 2.2) +
    ggplot2::scale_x_continuous(breaks = 1:7, labels = labels, limits = c(.75, 7.25)) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(.05, .08))) +
    ggplot2::labs(x = "Reported activity days per week",
                  y = "Unadjusted mean measured pulse (beats per minute)") +
    nhanes_plot_theme()
}

nhanes_plot_participation <- function(data) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("The ggplot2 package is required to create plots.")
  }
  ggplot2::ggplot(data, ggplot2::aes(x = Pulse)) +
    ggplot2::geom_histogram(bins = 30, na.rm = TRUE, fill = "#82B29A", color = "white") +
    ggplot2::labs(title = "Measured pulse distribution",
                  x = "Measured pulse (beats per minute)", y = "Participants") +
    nhanes_plot_theme()
}

nhanes_plot_pulse_by_activity <- function(data) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("The ggplot2 package is required to create plots.")
  }
  ggplot2::ggplot(data, ggplot2::aes(x = PhysActive, y = Pulse, fill = PhysActive)) +
    ggplot2::geom_boxplot(na.rm = TRUE, show.legend = FALSE) +
    ggplot2::scale_fill_manual(values = c(No = "#F2CC8E", Yes = "#82B29A")) +
    ggplot2::scale_x_discrete(labels = c(No = "Inactive", Yes = "Active")) +
    ggplot2::labs(title = "Measured pulse by physical activity participation",
                  x = "Physical activity participation", y = "Measured pulse (beats per minute)") +
    nhanes_plot_theme()
}

nhanes_plot_activity_by_sex <- function(data) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("The ggplot2 package is required to create plots.")
  }
  ggplot2::ggplot(data, ggplot2::aes(x = Sex, fill = PhysActive)) +
    ggplot2::geom_bar(position = "dodge") +
    ggplot2::scale_fill_manual(values = c(No = "#F2CC8E", Yes = "#82B29A")) +
    ggplot2::labs(title = "Physical activity participation by sex",
                  x = "Sex", y = "Participants", fill = "Physical activity") +
    nhanes_plot_theme()
}

nhanes_plot_missingness <- function(data, vars = c("Age", "Sex", "Race1", "SurveyYr",
                                                    "PhysActive", "Pulse", "BMI")) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("The ggplot2 package is required to create plots.")
  }
  missing <- nhanes_missingness(data, vars)
  ggplot2::ggplot(missing, ggplot2::aes(x = stats::reorder(variable, proportion), y = proportion)) +
    ggplot2::geom_col(fill = "#82B29A") + ggplot2::coord_flip() +
    ggplot2::scale_y_continuous(labels = function(x) paste0(round(100 * x), "%")) +
    ggplot2::labs(title = "Missingness of study variables", x = NULL, y = "Missing") +
    nhanes_plot_theme()
}
