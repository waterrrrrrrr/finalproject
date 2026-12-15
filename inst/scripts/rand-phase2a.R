# Phase 2A: prepare and describe the bundled RAND gunleg teaching dataset.
root <- if (file.exists("DESCRIPTION")) "." else file.path("..", "..")
source(file.path(root, "R", "rand-analysis.R"))
academic_colors <- c(cream = "#F4F1DE", terracotta = "#DF7A5E", indigo = "#3C405B",
                     sage = "#82B29A", gold = "#F2CC8E")
effect_colors <- c(Permissive = academic_colors[["terracotta"]], Restrictive = academic_colors[["sage"]])
region_colors <- c(Northeast = academic_colors[["indigo"]], Midwest = academic_colors[["sage"]],
                   South = academic_colors[["gold"]], West = academic_colors[["terracotta"]])
academic_theme <- function(base_size = 11) {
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
out_dir <- file.path(root, "results", "phase2a")
fig_dir <- file.path(out_dir, "figures")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

source_env <- new.env(parent = emptyenv())
load(file.path(root, "data", "gunleg.rda"), envir = source_env)
source_data <- source_env$gunleg
prepared <- rand_prepare_data(source_data)
d <- prepared$data
flow <- prepared$flow

# Audits distinguish exact duplication from shared state/year/class values.
key <- interaction(source_data$State, source_data$Effective.Date.Year,
                   source_data$Law.Class, drop = TRUE, lex.order = TRUE)
key_counts <- as.data.frame(table(key), stringsAsFactors = FALSE)
names(key_counts) <- c("state_year_lawclass_key", "records")
repeated_keys <- key_counts[key_counts$records > 1L, , drop = FALSE]
write.csv(flow, file.path(out_dir, "sample_selection.csv"), row.names = FALSE)
write.csv(data.frame(variable = names(source_data),
                     class = vapply(source_data, function(x) paste(class(x), collapse = "/"), character(1)),
                     missing_n = vapply(source_data, function(x) sum(is.na(x)), integer(1))),
          file.path(out_dir, "source_variable_audit.csv"), row.names = FALSE)
write.csv(data.frame(State = sort(unique(as.character(source_data$State)))),
          file.path(out_dir, "source_state_values.csv"), row.names = FALSE)
category_rows <- do.call(rbind, lapply(c("Effect", "Law.Class", "Type.of.Change"), function(v) {
  values <- sort(unique(as.character(source_data[[v]])))
  data.frame(variable = v, value = values, stringsAsFactors = FALSE)
}))
write.csv(category_rows, file.path(out_dir, "source_category_values.csv"), row.names = FALSE)
write.csv(repeated_keys, file.path(out_dir, "repeated_state_year_lawclass_keys.csv"), row.names = FALSE)

overall <- rand_entry_summary(d)
overall$unique_states <- length(unique(d$State))
overall$year_min <- min(d$EffectiveYear)
overall$year_max <- max(d$EffectiveYear)
overall$law_classes <- nlevels(d$LawClass)
region <- rand_entry_summary(d, "Region", complete = TRUE)
region$states_with_entries <- vapply(region$Region, function(r) {
  length(unique(d$State[d$Region == r]))
}, integer(1))
all_states <- data.frame(State = state.name, Region = as.character(rand_state_region(state.name)))
region$states_in_region <- vapply(region$Region, function(r) sum(all_states$Region == r), integer(1))
region_period <- rand_entry_summary(d, c("Region", "Period"), complete = TRUE)
period_summary <- rand_entry_summary(d, "Period", complete = TRUE)
annual <- rand_entry_summary(d, c("EffectiveYear", "Region"), complete = TRUE)
law_class <- rand_entry_summary(d, "LawClass", complete = TRUE)
state_summary <- rand_entry_summary(d, "State", complete = TRUE)
state_summary$Region <- as.character(rand_state_region(state_summary$State))
state_summary$has_entries <- state_summary$total_entries > 0L
law_region <- rand_entry_summary(d, c("Region", "LawClass"), complete = TRUE)

write.csv(overall, file.path(out_dir, "overall_summary.csv"), row.names = FALSE)
write.csv(region, file.path(out_dir, "region_summary.csv"), row.names = FALSE)
write.csv(region_period, file.path(out_dir, "region_period_summary.csv"), row.names = FALSE)
write.csv(period_summary, file.path(out_dir, "period_summary.csv"), row.names = FALSE)
write.csv(annual, file.path(out_dir, "annual_region_summary.csv"), row.names = FALSE)
write.csv(law_class, file.path(out_dir, "law_class_summary.csv"), row.names = FALSE)
write.csv(state_summary, file.path(out_dir, "state_summary.csv"), row.names = FALSE)
write.csv(law_region, file.path(out_dir, "law_class_by_region_summary.csv"), row.names = FALSE)

region_plot_data <- merge(region, as.data.frame(as.table(table(d$Region, d$Effect))),
                          by.x = "Region", by.y = "Var1", all.x = TRUE)
names(region_plot_data)[names(region_plot_data) == "Var2"] <- "Effect"
names(region_plot_data)[names(region_plot_data) == "Freq"] <- "entries"
region_plot_data$Region <- factor(as.character(region_plot_data$Region), levels = rand_region_levels())
region_plot_data$Effect <- factor(region_plot_data$Effect, levels = c("Permissive", "Restrictive"))
region_plot_data$proportion <- ifelse(region_plot_data$total_entries > 0,
                                      region_plot_data$entries / region_plot_data$total_entries, NA_real_)
region_plot_data$total_label <- paste0("N=", region_plot_data$total_entries)
ggplot2::ggsave(file.path(fig_dir, "regional-effect-proportions.png"),
  ggplot2::ggplot(region_plot_data, ggplot2::aes(Region, proportion, fill = Effect)) +
    ggplot2::geom_col(width = .72, color = "white") +
    ggplot2::geom_text(data = region, ggplot2::aes(x = Region, y = 1.035,
                    label = paste0("N=", total_entries)), inherit.aes = FALSE, size = 3) +
    ggplot2::scale_fill_manual(values = effect_colors) +
    ggplot2::scale_y_continuous(labels = function(x) paste0(round(100*x), "%"), limits = c(0, 1.1)) +
    ggplot2::labs(title = "Composition of legislative entries by region",
                  x = NULL, y = "Share of eligible entries", fill = "Recorded effect") +
    academic_theme(), width = 8, height = 5, dpi = 160)

heat_data <- region_period
heat_data$restrictive_percent <- 100 * heat_data$restrictive_proportion
heat_data$cell_label <- ifelse(heat_data$total_entries == 0, "No records",
                               paste0(round(heat_data$restrictive_percent), "%\nN=", heat_data$total_entries,
                                      ifelse(heat_data$total_entries < 20L, "*", "")))
heat_data$label_colour <- rand_heatmap_text_colour(heat_data$restrictive_percent)
ggplot2::ggsave(file.path(fig_dir, "region-period-restrictive-heatmap.png"),
  ggplot2::ggplot(heat_data, ggplot2::aes(Period, Region, fill = restrictive_percent)) +
    ggplot2::geom_tile(color = "white", linewidth = .4) +
    ggplot2::geom_text(ggplot2::aes(label = cell_label, color = label_colour), size = 3) +
    ggplot2::scale_color_identity() +
    ggplot2::scale_fill_gradientn(colours = c("#F4F1DE", "#DCE8D8", "#B7D5C2", "#82B29A", "#56866E"),
                                 limits = c(0, 100), breaks = seq(0, 100, 20), na.value = "#E4E4E4",
                                 name = "Restrictive entries (%)") +
    ggplot2::labs(title = "Restrictive-entry share by region and five-year period",
                  x = "Effective year period", y = NULL,
                  caption = "Cell labels show the restrictive percentage and entry count; * denotes N < 20.") +
    academic_theme() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 25, hjust = 1)),
  width = 9, height = 5, dpi = 160)

annual_effect <- expand.grid(EffectiveYear = 2000:2024,
                             Effect = c("Permissive", "Restrictive"),
                             stringsAsFactors = FALSE)
counts_by_effect <- as.data.frame(table(d$EffectiveYear, d$Effect), stringsAsFactors = FALSE)
names(counts_by_effect) <- c("EffectiveYear", "Effect", "entries")
counts_by_effect$EffectiveYear <- as.integer(as.character(counts_by_effect$EffectiveYear))
annual_effect <- merge(annual_effect, counts_by_effect,
                       by = c("EffectiveYear", "Effect"), all.x = TRUE)
annual_effect$entries[is.na(annual_effect$entries)] <- 0L
ggplot2::ggsave(file.path(fig_dir, "annual-entry-counts-by-effect.png"),
  ggplot2::ggplot(annual_effect, ggplot2::aes(EffectiveYear, entries, color = Effect)) +
    ggplot2::geom_line(linewidth = .8) + ggplot2::geom_point(size = 1.5) +
    ggplot2::scale_color_manual(values = effect_colors) +
    ggplot2::scale_x_continuous(breaks = seq(2000, 2024, 4)) +
    ggplot2::labs(title = "Annual counts of eligible legislative entries",
                  x = "Effective year", y = "Entry records", color = "Recorded effect") +
    academic_theme(), width = 8, height = 5, dpi = 160)

class_long <- rbind(
  data.frame(LawClass = law_class$LawClass, Effect = "Restrictive", entries = law_class$restrictive_entries,
             total = law_class$total_entries),
  data.frame(LawClass = law_class$LawClass, Effect = "Permissive", entries = law_class$permissive_entries,
             total = law_class$total_entries)
)
class_long <- class_long[class_long$entries > 0, , drop = FALSE]
class_long$Effect <- factor(class_long$Effect, levels = c("Permissive", "Restrictive"))
class_long$proportion <- class_long$entries / class_long$total
ggplot2::ggsave(file.path(fig_dir, "law-class-effect-composition.png"),
  ggplot2::ggplot(class_long, ggplot2::aes(LawClass, proportion, fill = Effect)) +
    ggplot2::geom_col(width = .75) +
    ggplot2::geom_text(data = unique(class_long[c("LawClass", "total")]),
      ggplot2::aes(LawClass, 1.03, label = paste0("N=", total)), inherit.aes = FALSE, size = 2.8) +
    ggplot2::coord_flip() + ggplot2::scale_fill_manual(values = effect_colors, name = "Recorded effect") +
    ggplot2::scale_y_continuous(labels = function(x) paste0(round(100*x), "%"), limits = c(0, 1.1)) +
    ggplot2::labs(title = "Legislative entry composition by law class",
                  x = NULL, y = "Share of entries within law class") + academic_theme(10),
  width = 10, height = 8, dpi = 160)

state_plot_data <- state_summary[state_summary$total_entries > 0, , drop = FALSE]
ggplot2::ggsave(file.path(fig_dir, "state-entry-counts-by-region.png"),
  ggplot2::ggplot(state_plot_data, ggplot2::aes(total_entries,
      stats::reorder(State, total_entries), color = Region)) +
    ggplot2::geom_point(size = 2) +
    ggplot2::geom_text(ggplot2::aes(label = total_entries), nudge_x = 1.5, size = 2.8,
                       show.legend = FALSE) +
    ggplot2::facet_grid(Region ~ ., scales = "free_y", space = "free_y") +
    ggplot2::scale_color_manual(values = region_colors) +
    ggplot2::labs(title = "Eligible legislative-entry counts by state",
                  x = "Entry records (points labeled with N)", y = NULL, color = "Region") +
    academic_theme(9) + ggplot2::theme(legend.position = "none"),
  width = 8, height = 11, dpi = 160)

region_ordered <- region[order(region$restrictive_proportion), , drop = FALSE]
low_region <- region_ordered[1, ]
high_region <- region_ordered[nrow(region_ordered), ]
small_cells <- region_period[region_period$total_entries < 20L, , drop = FALSE]
top_states <- state_summary[order(-state_summary$total_entries, state_summary$State), , drop = FALSE]
no_record_states <- state_summary[state_summary$total_entries == 0L, , drop = FALSE]
annual_region_totals <- aggregate(total_entries ~ EffectiveYear, annual, sum)
peak_year <- annual_region_totals[which.max(annual_region_totals$total_entries), ]
trough_year <- annual_region_totals[which.min(annual_region_totals$total_entries), ]
class_spread <- aggregate(restrictive_proportion ~ LawClass, law_region,
                          function(x) diff(range(x, na.rm = TRUE)))
class_spread <- class_spread[is.finite(class_spread$restrictive_proportion), , drop = FALSE]
largest_spread_index <- if (nrow(class_spread)) which.max(class_spread$restrictive_proportion) else integer()
largest_spread_class <- if (length(largest_spread_index)) class_spread$LawClass[largest_spread_index] else NA
largest_spread <- if (length(largest_spread_index)) class_spread$restrictive_proportion[largest_spread_index] else NA_real_
largest_class_rows <- if (!is.na(largest_spread_class)) law_region[law_region$LawClass == largest_spread_class, , drop = FALSE] else law_region[0, ]
top10_total <- sum(head(top_states$total_entries, 10))
sparse_law_classes <- law_class[law_class$total_entries < 10L, , drop = FALSE]
type_change_final <- as.data.frame(table(factor(d$Type.of.Change,
  levels = c("Implement", "Modify", "Repeal", "See note"))), stringsAsFactors = FALSE)
names(type_change_final) <- c("Type.of.Change", "records")

capture.output({
  cat("Phase 2A RAND data preparation and exploratory analysis\n\n")
  cat("Source snapshot: repository data/gunleg.rda. Local R/data.R documentation points to RAND tool report v4; no local build/download script or version manifest establishes exact correspondence to a later RAND release.\n")
  cat("Source dimensions:", nrow(source_data), "rows x", ncol(source_data), "columns\n")
  cat("Source fields and classes:\n")
  print(data.frame(variable = names(source_data), class = vapply(source_data, function(x) paste(class(x), collapse = "/"), character(1))), row.names = FALSE)
  cat("Effect categories:", paste(sort(unique(source_data$Effect)), collapse = "; "), "\n")
  cat("Law-class categories:", length(unique(source_data$Law.Class)), "\n")
  cat("Type-of-change categories:", paste(sort(unique(source_data$Type.of.Change)), collapse = "; "), "\n")
  cat("Exact duplicate rows:", sum(duplicated(source_data)), "; rows belonging to duplicate groups:", sum(duplicated(source_data) | duplicated(source_data, fromLast = TRUE)), "\n")
  cat("Repeated Law.ID rows:", sum(duplicated(source_data$Law.ID)), "; repeated IDs:", length(unique(source_data$Law.ID[duplicated(source_data$Law.ID)])), "\n")
  cat("State-year-law-class keys with multiple records:", nrow(repeated_keys), "; records in such keys:", sum(repeated_keys$records), "(retained as distinct entries)\n")
  cat("Source year range:", paste(prepared$audit$source_year_range, collapse = "–"), "; source state values:", length(prepared$audit$states_in_source), "\n\n")
  cat("Sample selection flow:\n"); print(flow, row.names = FALSE)
  cat("\nCore missingness and out-of-scope counts:\n")
  print(data.frame(variable = c("State", "Effective.Date.Year", "Effect", "Law.Class", "Law.ID"),
    missing_n = c(prepared$audit$missing_state_rows, prepared$audit$missing_year_rows,
      sum(is.na(source_data$Effect)), sum(is.na(source_data$Law.Class)),
      prepared$audit$missing_law_id_rows),
    out_of_scope_or_invalid_n = c(prepared$audit$out_of_scope_state_rows,
      sum(!is.na(source_data$Effective.Date.Year) & !source_data$Effective.Date.Year %in% 2000:2024),
      sum(!is.na(source_data$Effect) & !source_data$Effect %in% c("Restrictive", "Permissive")),
      sum(!is.na(source_data$Law.Class) & !nzchar(trimws(source_data$Law.Class))), 0L)), row.names = FALSE)
  cat("\nFinal sample:", nrow(d), "entries;", length(unique(d$State)), "states; years",
      min(d$EffectiveYear), "to", max(d$EffectiveYear), ";", nlevels(d$LawClass), "law classes.\n")
  cat("\nOverall Effect summary:\n"); print(overall, row.names = FALSE)
  cat("\nRegion summary:\n"); print(region, row.names = FALSE)
  cat("\nRegion x period summary:\n"); print(region_period, row.names = FALSE)
  cat("\nOverall period summary:\n"); print(period_summary, row.names = FALSE)
  cat("\nType of legislative change in final sample:\n"); print(type_change_final, row.names = FALSE)
  cat("\nAnnual total records: ", peak_year$EffectiveYear, " has the highest count (", peak_year$total_entries,
      "); ", trough_year$EffectiveYear, " the lowest (", trough_year$total_entries, ").\n", sep = "")
  cat("Region-period cells with fewer than 20 records:", nrow(small_cells), "\n"); print(small_cells, row.names = FALSE)
  cat("\nLaw class summary:\n"); print(law_class, row.names = FALSE)
  cat("Law classes with fewer than 10 eligible entries:", nrow(sparse_law_classes), "\n")
  print(sparse_law_classes, row.names = FALSE)
  cat("Largest observed range in restrictive proportion across regions is for law class:", largest_spread_class,
      sprintf("(range %.1f percentage points)", 100 * largest_spread), "\n")
  cat("Class summary across regions:\n"); print(largest_class_rows, row.names = FALSE)
  cat("\nTop states by records:\n"); print(head(top_states, 10), row.names = FALSE)
  cat("Top 10 states account for ", top10_total, " of ", nrow(d), " records (",
      sprintf("%.1f%%", 100 * top10_total / nrow(d)), ").\n", sep = "")
  cat("States with no eligible records:", if (nrow(no_record_states)) paste(as.character(no_record_states$State), collapse = ", ") else "None", "\n")
  cat("Highest region restrictive-entry share:", as.character(high_region$Region),
      sprintf("(%.1f%%; N=%d)", 100 * high_region$restrictive_proportion, high_region$total_entries), "\n")
  cat("Lowest region restrictive-entry share:", as.character(low_region$Region),
      sprintf("(%.1f%%; N=%d)", 100 * low_region$restrictive_proportion, low_region$total_entries), "\n")
  cat("\nInterpretation is limited to record counts in the included law classes and years. It does not estimate unique laws, political preferences, effectiveness, mortality effects, or current state law strictness.\n")
}, file = file.path(out_dir, "phase2a-audit-report.txt"))

cat("Wrote Phase 2A outputs to", normalizePath(out_dir), "\n")
