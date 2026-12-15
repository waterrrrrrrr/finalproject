# Phase 2B: regional associations and state-level robustness checks.
root <- if (file.exists("DESCRIPTION")) "." else file.path("..", "..")
source(file.path(root, "R", "rand-analysis.R"))
academic_colors <- c(cream = "#F4F1DE", terracotta = "#DF7A5E", indigo = "#3C405B",
                     sage = "#82B29A", gold = "#F2CC8E")
region_colors <- c(Northeast = academic_colors[["indigo"]], Midwest = academic_colors[["sage"]],
                   South = academic_colors[["gold"]], West = academic_colors[["terracotta"]])
model_colors <- c("M1: Unadjusted" = academic_colors[["indigo"]],
                  "M2: + Linear year" = academic_colors[["sage"]],
                  "M3: + Period" = academic_colors[["terracotta"]],
                  "M4: + Law class (BR)" = academic_colors[["gold"]])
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
out_dir <- file.path(root, "results", "phase2b")
fig_dir <- file.path(out_dir, "figures")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

required_packages <- c("brglm2", "sandwich", "detectseparation", "ggplot2")
missing_packages <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages)) stop("Install required analysis packages: ", paste(missing_packages, collapse = ", "))

source_env <- new.env(parent = emptyenv())
load(file.path(root, "data", "gunleg.rda"), envir = source_env)
prepared <- rand_prepare_data(source_env$gunleg)
df <- rand_prepare_regression_data(prepared$data)
if (nrow(df) != 550L) stop("Phase 2B requires the approved 550-entry Phase 2A sample.")

# Check the existing Phase 2A flow and computed summaries without touching gunleg.rda.
phase2a_dir <- file.path(root, "results", "phase2a")
flow <- read.csv(file.path(phase2a_dir, "sample_selection.csv"), check.names = FALSE)
region_phase2a <- read.csv(file.path(phase2a_dir, "region_summary.csv"), check.names = FALSE)
region_period_phase2a <- read.csv(file.path(phase2a_dir, "region_period_summary.csv"), check.names = FALSE)
period_phase2a <- read.csv(file.path(phase2a_dir, "period_summary.csv"), check.names = FALSE)
annual_phase2a <- read.csv(file.path(phase2a_dir, "annual_region_summary.csv"), check.names = FALSE)
lawclass_phase2a <- read.csv(file.path(phase2a_dir, "law_class_summary.csv"), check.names = FALSE)
state_phase2a <- read.csv(file.path(phase2a_dir, "state_summary.csv"), check.names = FALSE)
region_fresh <- rand_entry_summary(df, "Region", complete = TRUE)
region_period_fresh <- rand_entry_summary(df, c("Region", "Period"), complete = TRUE)
period_fresh <- rand_entry_summary(df, "Period", complete = TRUE)
annual_fresh <- rand_entry_summary(df, c("EffectiveYear", "Region"), complete = TRUE)
lawclass_fresh <- rand_entry_summary(df, "LawClass", complete = TRUE)
state_fresh <- rand_entry_summary(df, "State", complete = TRUE)
same_group_summary <- function(saved, fresh, keys, measures) {
  joined <- merge(saved, fresh, by = keys, all = TRUE, suffixes = c(".saved", ".fresh"))
  if (nrow(joined) != nrow(saved) || nrow(joined) != nrow(fresh)) return(FALSE)
  all(vapply(measures, function(measure) {
    x <- joined[[paste0(measure, ".saved")]]
    y <- joined[[paste0(measure, ".fresh")]]
    same_missing <- is.na(x) == is.na(y)
    all(same_missing & (is.na(x) | abs(x - y) < 1e-12))
  }, logical(1)))
}
phase2a_figures <- list.files(file.path(phase2a_dir, "figures"), pattern = "\\.png$", full.names = TRUE)
checks <- data.frame(
  check = c("Source rows", "50-state rows after excluding D.C.", "D.C. exclusions",
            "Eligible 2000-2024 rows after year exclusions", "Year-range exclusions after D.C.",
            "Regional table totals", "Region-period table totals", "Regional count identities",
            "Region-period count identities", "Regional percentages recompute from denominators",
            "Region-period percentages recompute from denominators", "Regional summary matches recalculation",
            "Region-period summary matches recalculation", "Period summary matches recalculation",
            "Annual-region summary matches recalculation", "Law-class summary matches recalculation",
            "State summary matches recalculation", "Five Phase 2A figures exist and are nonempty"),
  observed = c(nrow(source_env$gunleg), flow$records_retained[2], flow$excluded_at_stage[2],
               tail(flow$records_retained, 1), flow$excluded_at_stage[3],
               sum(region_phase2a$total_entries), sum(region_period_phase2a$total_entries),
               as.integer(all(region_phase2a$restrictive_entries + region_phase2a$permissive_entries == region_phase2a$total_entries)),
               as.integer(all(region_period_phase2a$restrictive_entries + region_period_phase2a$permissive_entries == region_period_phase2a$total_entries)),
               as.integer(all(abs(region_phase2a$restrictive_proportion - region_phase2a$restrictive_entries / region_phase2a$total_entries) < 1e-12)),
               as.integer(all(abs(region_period_phase2a$restrictive_proportion - region_period_phase2a$restrictive_entries / region_period_phase2a$total_entries) < 1e-12)),
               as.integer(same_group_summary(region_phase2a, region_fresh, "Region", c("total_entries", "restrictive_entries", "permissive_entries", "restrictive_proportion", "permissive_proportion"))),
               as.integer(same_group_summary(region_period_phase2a, region_period_fresh, c("Region", "Period"), c("total_entries", "restrictive_entries", "permissive_entries", "restrictive_proportion", "permissive_proportion"))),
               as.integer(same_group_summary(period_phase2a, period_fresh, "Period", c("total_entries", "restrictive_entries", "permissive_entries", "restrictive_proportion", "permissive_proportion"))),
               as.integer(same_group_summary(annual_phase2a, annual_fresh, c("EffectiveYear", "Region"), c("total_entries", "restrictive_entries", "permissive_entries", "restrictive_proportion", "permissive_proportion"))),
               as.integer(same_group_summary(lawclass_phase2a, lawclass_fresh, "LawClass", c("total_entries", "restrictive_entries", "permissive_entries", "restrictive_proportion", "permissive_proportion"))),
               as.integer(same_group_summary(state_phase2a, state_fresh, "State", c("total_entries", "restrictive_entries", "permissive_entries", "restrictive_proportion", "permissive_proportion"))),
               as.integer(length(phase2a_figures) == 5L && all(file.info(phase2a_figures)$size > 0))
  ),
  expected = c(1902, 1845, 57, 550, 1295, 550, 550, rep(1, 11)),
  stringsAsFactors = FALSE
)
checks$passed <- checks$observed == checks$expected
if (!all(checks$passed)) stop("A Phase 2A sample-flow or summary consistency check failed.")
write.csv(checks, file.path(out_dir, "phase2a_consistency_checks.csv"), row.names = FALSE)

# Region-by-effect association and pairwise descriptive percentage-point contrasts.
association <- rand_region_association(df)
contingency <- data.frame(Region = rownames(association$counts),
                          as.data.frame.matrix(association$counts), check.names = FALSE)
write.csv(contingency, file.path(out_dir, "region_effect_contingency.csv"), row.names = FALSE)
write.csv(association$region_proportions, file.path(out_dir, "regional_restrictive_proportions.csv"), row.names = FALSE)
write.csv(association$pairwise_differences, file.path(out_dir, "regional_pairwise_differences.csv"), row.names = FALSE)

# Inspect zero cells before fitting adjusted models with all 20 original LawClass levels.
law_effect <- as.data.frame.matrix(xtabs(~ LawClass + Effect, data = df, drop.unused.levels = FALSE))
law_effect$LawClass <- rownames(law_effect)
law_effect$total_entries <- rowSums(law_effect[c("Permissive", "Restrictive")])
law_effect$single_effect <- law_effect$Permissive == 0 | law_effect$Restrictive == 0
law_effect$effect_only <- ifelse(law_effect$Permissive == 0, "Restrictive only",
                                 ifelse(law_effect$Restrictive == 0, "Permissive only", "Both effects"))
write.csv(law_effect, file.path(out_dir, "law_class_effect_contingency.csv"), row.names = FALSE)

formulas <- list(
  "Model 1: Unadjusted region" = Restrictive ~ Region,
  "Model 2: Linear year adjusted" = Restrictive ~ Region + YearCentered,
  "Model 3: Categorical period adjusted" = Restrictive ~ Region + Period,
  "Model 4: Bias-reduced law-class adjusted" = Restrictive ~ Region + Period + LawClass
)
fit_capture_warnings <- function(formula, method = "glm.fit", ...) {
  warning_text <- character()
  fit <- withCallingHandlers(
    stats::glm(formula, family = stats::binomial(), data = df, method = method, ...),
    warning = function(w) {
      warning_text <<- c(warning_text, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  list(model = fit, warnings = warning_text)
}
m1 <- fit_capture_warnings(formulas[[1]])
m2 <- fit_capture_warnings(formulas[[2]])
m3 <- fit_capture_warnings(formulas[[3]])
mle4 <- fit_capture_warnings(formulas[[4]])
separation_fit <- stats::glm(formulas[[4]], family = stats::binomial(), data = df,
                             method = detectseparation::detect_separation)
m4 <- fit_capture_warnings(formulas[[4]], method = brglm2::brglmFit, type = "AS_mean")
fits <- list(m1$model, m2$model, m3$model, m4$model)
if (!all(vapply(fits, stats::nobs, numeric(1)) == nrow(df))) stop("Models do not use the same 550 records.")
if (!all(vapply(fits, function(x) isTRUE(x$converged), logical(1)))) stop("At least one fitted model did not converge.")
if (!all(is.finite(stats::coef(m4$model)))) stop("Mean bias-reduced estimates are not all finite.")

# State-clustered HC1 covariance with cluster adjustment for Models 1-3.
clusters <- as.character(df$State)
cluster_count <- length(unique(clusters))
cluster_table <- data.frame(Model = names(formulas)[1:3], sample_n = vapply(fits[1:3], stats::nobs, numeric(1)),
                           cluster_count = cluster_count, cluster_vector_length = length(clusters),
                           row_alignment_verified = NA)
cluster_covariances <- vector("list", 3L)
for (i in 1:3) {
  mf <- stats::model.frame(fits[[i]])
  idx <- match(row.names(mf), row.names(df))
  aligned <- !anyNA(idx) && length(idx) == length(clusters) &&
    identical(as.character(df$State[idx]), clusters)
  cluster_table$row_alignment_verified[i] <- aligned
  if (!aligned || stats::nobs(fits[[i]]) != length(clusters)) stop("Cluster IDs do not align with model rows.")
  cluster_covariances[[i]] <- sandwich::vcovCL(fits[[i]], cluster = clusters,
                                               type = "HC1", cadjust = TRUE)
}
write.csv(cluster_table, file.path(out_dir, "cluster_inference_audit.csv"), row.names = FALSE)

regional_effect_rows <- list()
for (i in seq_along(fits)) {
  fit <- fits[[i]]
  is_clustered <- i <= 3L
  covariance <- if (is_clustered) cluster_covariances[[i]] else stats::vcov(fit)
  inference <- if (is_clustered) {
    "State-clustered sandwich HC1; cluster correction; t reference with G-1 df"
  } else {
    "brglm2 mean bias reduction; model-based Wald uncertainty; not state-clustered"
  }
  reference_df <- if (is_clustered) cluster_count - 1L else Inf
  critical <- if (is.finite(reference_df)) stats::qt(.975, reference_df) else stats::qnorm(.975)
  for (region in c("Northeast", "South", "West")) {
    term <- paste0("Region", region)
    estimate <- unname(stats::coef(fit)[term])
    se <- sqrt(unname(covariance[term, term]))
    lo <- estimate - critical * se
    hi <- estimate + critical * se
    p <- if (is.finite(reference_df)) 2 * stats::pt(-abs(estimate / se), reference_df) else 2 * stats::pnorm(-abs(estimate / se))
    regional_effect_rows[[length(regional_effect_rows) + 1L]] <- data.frame(
      Model = names(formulas)[i], Region = region, Reference_region = "Midwest",
      sample_n = stats::nobs(fit), clusters = if (is_clustered) cluster_count else NA_integer_,
      log_odds = estimate, standard_error = se, log_odds_ci_low = lo, log_odds_ci_high = hi,
      odds_ratio = exp(estimate), or_ci_low = exp(lo), or_ci_high = exp(hi), p_value = p,
      uncertainty_method = inference, stringsAsFactors = FALSE
    )
  }
}
regional_effects <- do.call(rbind, regional_effect_rows)
write.csv(regional_effects, file.path(out_dir, "regional_model_effects.csv"), row.names = FALSE)

# MLE diagnostics are reported even when glm returns converged=TRUE.
mle_coef <- stats::coef(mle4$model)
mle_summary <- summary(mle4$model)$coefficients
mle_pred <- stats::fitted(mle4$model)
separation_coef <- stats::coef(separation_fit)
separation_terms <- names(separation_coef)[!is.finite(separation_coef)]
diagnostics <- data.frame(
  item = c("Law classes with only one observed Effect", "Entries in single-Effect classes",
           "MLE warnings", "MLE converged", "MLE boundary flag", "MLE iterations",
           "Largest absolute finite MLE coefficient", "Largest MLE standard error",
           "MLE fitted probabilities below 1e-6", "MLE fitted probabilities above 1-1e-6",
           "Formal separation detected", "Infinite MLE coefficient count",
           "Mean bias-reduced model warnings", "Mean bias-reduced model converged",
           "Mean bias-reduced coefficients all finite"),
  value = c(sum(law_effect$single_effect), sum(law_effect$total_entries[law_effect$single_effect]),
            paste(mle4$warnings, collapse = " | "), mle4$model$converged, mle4$model$boundary,
            mle4$model$iter, max(abs(mle_coef), na.rm = TRUE), max(mle_summary[, "Std. Error"], na.rm = TRUE),
            sum(mle_pred < 1e-6), sum(mle_pred > 1 - 1e-6), any(!is.finite(separation_coef)),
            length(separation_terms), paste(m4$warnings, collapse = " | "), m4$model$converged,
            all(is.finite(stats::coef(m4$model)))),
  stringsAsFactors = FALSE
)
write.csv(diagnostics, file.path(out_dir, "separation_diagnostics.csv"), row.names = FALSE)
write.csv(data.frame(term = names(separation_coef), separation_coefficient = as.numeric(separation_coef),
                     infinite_mle = !is.finite(separation_coef)),
          file.path(out_dir, "separation_parameter_diagnostics.csv"), row.names = FALSE)

# Entry-weighted versus equally state-weighted descriptive summaries.
weighted <- rand_weighted_region_summary(df)
write.csv(weighted, file.path(out_dir, "entry_vs_state_weighted.csv"), row.names = FALSE)
state_rates <- aggregate(Restrictive ~ State + Region, data = df, FUN = mean)
names(state_rates)[names(state_rates) == "Restrictive"] <- "state_restrictive_proportion"
state_rates$entries <- as.integer(table(factor(df$State, levels = state.name))[as.character(state_rates$State)])
write.csv(state_rates, file.path(out_dir, "state_level_restrictive_proportions.csv"), row.names = FALSE)

# Leave-one-state-out influence is descriptive and retains every state.
loo <- rand_leave_one_state_out(df)
loo_summary <- rand_leave_one_state_summary(df, loo)
write.csv(loo, file.path(out_dir, "leave_one_state_out.csv"), row.names = FALSE)
write.csv(loo_summary, file.path(out_dir, "leave_one_state_out_region_summary.csv"), row.names = FALSE)
if (nrow(loo) != 50L) stop("Leave-one-state-out output must include all 50 states.")

# Static figures.
plot_effects <- regional_effects
plot_effects$Inference <- ifelse(grepl("Model 4", plot_effects$Model), "Model-based, not clustered", "State-clustered HC1")
plot_effects$Model <- factor(plot_effects$Model, levels = names(formulas),
                             labels = c("M1: Unadjusted", "M2: + Linear year",
                                        "M3: + Period", "M4: + Law class (BR)"))
plot_effects$Region <- factor(plot_effects$Region, levels = c("Northeast", "South", "West"))
ggplot2::ggsave(file.path(fig_dir, "regional-odds-ratio-comparison.png"),
  ggplot2::ggplot(plot_effects, ggplot2::aes(odds_ratio, Region, color = Model, shape = Inference)) +
    ggplot2::geom_vline(xintercept = 1, linetype = 2, color = "grey50") +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = or_ci_low, xmax = or_ci_high),
                           orientation = "y", position = ggplot2::position_dodge(width = .65), width = .18) +
    ggplot2::geom_point(position = ggplot2::position_dodge(width = .65), size = 2.4) +
    ggplot2::scale_x_log10() +
    ggplot2::scale_color_manual(values = model_colors) +
    ggplot2::guides(color = ggplot2::guide_legend(nrow = 2, byrow = TRUE),
                    shape = ggplot2::guide_legend(nrow = 1)) +
    ggplot2::labs(title = "Regional odds ratios relative to the Midwest",
                  x = "Odds ratio (log scale)", y = NULL, color = "Model", shape = "Uncertainty") +
    academic_theme(10) + ggplot2::theme(legend.position = "bottom", legend.box = "vertical"),
  width = 10, height = 6.5, dpi = 160)

weighted_long <- rbind(
  data.frame(Region = weighted$Region, Weighting = "Entry-weighted", proportion = weighted$entry_weighted_proportion),
  data.frame(Region = weighted$Region, Weighting = "State-weighted", proportion = weighted$state_weighted_proportion)
)
weighted_long$Region <- factor(weighted_long$Region, levels = rand_region_levels())
ggplot2::ggsave(file.path(fig_dir, "entry-vs-state-weighted.png"),
  ggplot2::ggplot(weighted_long, ggplot2::aes(Region, proportion, fill = Weighting)) +
    ggplot2::geom_col(position = ggplot2::position_dodge(width = .76), width = .68) +
    ggplot2::scale_fill_manual(values = c("Entry-weighted" = academic_colors[["sage"]], "State-weighted" = academic_colors[["gold"]])) +
    ggplot2::scale_y_continuous(labels = function(x) paste0(round(100 * x), "%"), limits = c(0, 1)) +
    ggplot2::labs(title = "Regional restrictive-entry proportions by weighting",
                  x = NULL, y = "Restrictive entries (%)", fill = "Weighting") +
    academic_theme(), width = 8, height = 5, dpi = 160)

loo$Region <- factor(loo$Region, levels = rand_region_levels())
loo$State_plot <- stats::reorder(loo$State, loo$absolute_change_pp)
most_influential <- loo[ave(loo$absolute_change_pp, loo$Region,
                            FUN = function(x) x == max(x, na.rm = TRUE)) == 1, , drop = FALSE]
ggplot2::ggsave(file.path(fig_dir, "leave-one-state-out-influence.png"),
  ggplot2::ggplot(loo, ggplot2::aes(change_pp, State_plot, color = Region)) +
    ggplot2::geom_vline(xintercept = 0, linetype = 2, color = "grey50") +
    ggplot2::geom_segment(ggplot2::aes(x = 0, xend = change_pp, yend = State_plot), linewidth = .45) +
    ggplot2::geom_point(size = 1.8) +
    ggplot2::geom_text(data = most_influential, ggplot2::aes(label = State),
                       nudge_y = .28, show.legend = FALSE, size = 2.8) +
    ggplot2::facet_grid(Region ~ ., scales = "free_y", space = "free_y") +
    ggplot2::scale_color_manual(values = region_colors) +
    ggplot2::labs(title = "Change in regional share after omitting each state",
                  x = "Change in restrictive proportion (percentage points)", y = NULL) +
    academic_theme(9) + ggplot2::theme(legend.position = "none"),
  width = 8, height = 10, dpi = 160)

loo_range <- merge(weighted, loo_summary, by = "Region", sort = FALSE)
loo_range$Region <- factor(loo_range$Region, levels = rand_region_levels())
ggplot2::ggsave(file.path(fig_dir, "leave-one-state-out-regional-range.png"),
  ggplot2::ggplot(loo_range, ggplot2::aes(y = Region)) +
    ggplot2::geom_segment(ggplot2::aes(x = loo_minimum, xend = loo_maximum, yend = Region),
                          linewidth = 1.1, color = academic_colors[["indigo"]]) +
    ggplot2::geom_point(ggplot2::aes(x = entry_weighted_proportion), color = academic_colors[["sage"]], size = 2.8) +
    ggplot2::scale_x_continuous(labels = function(x) paste0(round(100 * x), "%"), limits = c(0, 1)) +
    ggplot2::labs(title = "Regional shares and leave-one-state-out ranges",
                  x = "Restrictive entries (%)", y = NULL,
                  caption = "Point: full entry-weighted proportion; line: minimum–maximum after omitting one state.") +
    academic_theme(), width = 8, height = 5, dpi = 160)

package_versions <- data.frame(package = required_packages,
                               version = vapply(required_packages, function(p) as.character(utils::packageVersion(p)), character(1)))
write.csv(package_versions, file.path(out_dir, "analysis_package_versions.csv"), row.names = FALSE)

capture.output({
  cat("Phase 2B RAND regression and robustness analysis\n\n")
  cat("Input: bundled data/gunleg.rda; sample: 550 eligible legislative entries; no raw-data download or modification.\n")
  cat("Phase 2A flow validation:\n"); print(checks, row.names = FALSE)
  cat("\nRegion x Effect counts:\n"); print(contingency, row.names = FALSE)
  cat("\nRegional restrictive proportions:\n"); print(association$region_proportions, row.names = FALSE)
  cat("\nPairwise regional differences in percentage points (region_1 minus region_2):\n"); print(association$pairwise_differences, row.names = FALSE)
  cat("Cramer's V:", association$cramer_v, "\n")
  cat("Ordinary Pearson chi-square:", association$pearson_chisq, "df", association$pearson_df,
      "p", association$pearson_p, "(record independence is not assured; descriptive reference only).\n")
  cat("Model coding: Region reference Midwest; unordered treatment-coded Period reference 2000–2004; YearCentered = EffectiveYear - 2012.\n")
  cat("\nLawClass x Effect table and separation flags:\n"); print(law_effect, row.names = FALSE)
  cat("\nSeparation diagnostics:\n"); print(diagnostics, row.names = FALSE)
  cat("\nInfinite MLE coefficients detected in terms:\n"); print(separation_terms)
  cat("MLE warnings:", if (length(mle4$warnings)) paste(mle4$warnings, collapse = " | ") else "None", "\n")
  cat("Mean bias-reduced model warnings:", if (length(m4$warnings)) paste(m4$warnings, collapse = " | ") else "None", "\n")
  cat("\nRegional model effects (ORs relative to Midwest):\n"); print(regional_effects, row.names = FALSE)
  cat("\nCluster inference audit:\n"); print(cluster_table, row.names = FALSE)
  cat("\nEntry-weighted versus state-weighted summary:\n"); print(weighted, row.names = FALSE)
  cat("States with eligible entries:", sum(weighted$eligible_states),
      "(expected U.S. 50-state coverage = 50):", sum(weighted$eligible_states) == 50L, "\n")
  cat("\nLeave-one-state-out regional summaries:\n"); print(loo_summary, row.names = FALSE)
  cat("\nLeave-one-state-out ranking changed under any single-state exclusion:", any(loo$ranking_changed, na.rm = TRUE), "\n")
  cat("\nAnalysis package versions:\n"); print(package_versions, row.names = FALSE)
  cat("\nInterpretation notes: Model 4 uses mean bias reduction for finite estimates; its model-based uncertainty is not corrected for within-state dependence. Models 1-3 use state-clustered HC1 covariance with the cluster correction and t_(G-1) reference (G =", cluster_count, "). Entry- and state-weighted summaries are descriptive weights, not population or survey weights. Leave-one-state-out results describe sensitivity and do not justify deleting states. Odds ratios are not risk ratios and are non-collapsible; adjusted changes are not attributed solely to confounding.\n")
}, file = file.path(out_dir, "phase2b-analysis-report.txt"))

cat("Wrote Phase 2B outputs to", normalizePath(out_dir), "\n")
