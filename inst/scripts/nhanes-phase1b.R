# Phase 1B: physical activity participation regression and source audit.
root <- if (file.exists("DESCRIPTION")) "." else file.path("..", "..")
source(file.path(root, "R", "nhanes-analysis.R"))
diagnostic_colors <- c(indigo = "#3C405B", terracotta = "#DF7A5E", gold = "#F2CC8E")
out_dir <- file.path(root, "results", "phase1b")
fig_dir <- file.path(out_dir, "figures")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

nh <- NHANES::NHANES
raw <- NHANES::NHANESraw
prepared <- nhanes_prepare_participation(nh)
df <- prepared$unique_id
model_vars <- c("Pulse", "PhysActive", "Age", "Sex", "Race1")
df <- df[stats::complete.cases(df[model_vars]), , drop = FALSE]
df$PhysActive <- stats::relevel(factor(df$PhysActive), ref = "No")
stopifnot(nrow(df) == 1870L, sum(df$PhysActive == "Yes") == 1125L,
          sum(df$PhysActive == "No") == 745L)

model1 <- stats::lm(Pulse ~ PhysActive, data = df)
model2 <- stats::lm(Pulse ~ PhysActive + Age + Sex + Race1, data = df)
extract_model <- function(model, name) {
  sm <- summary(model)
  ci <- stats::confint(model)
  co <- as.data.frame(sm$coefficients)
  data.frame(model = name, term = rownames(co), estimate = co[, 1],
             std_error = co[, 2], conf_low = ci[, 1], conf_high = ci[, 2],
             p_value = co[, 4], n = stats::nobs(model), r_squared = sm$r.squared,
             row.names = NULL)
}
coefficients <- rbind(extract_model(model1, "Model 1"), extract_model(model2, "Model 2"))
write.csv(coefficients, file.path(out_dir, "model_coefficients.csv"), row.names = FALSE)

# Model 2 diagnostic plots; no observations are removed.
png(file.path(fig_dir, "model2-diagnostics.png"), width = 1400, height = 1400, res = 160)
op <- par(mfrow = c(2, 2))
plot(model2, which = c(1, 2, 3, 4), col = diagnostic_colors[["indigo"]],
     panel = function(x, y, ...) graphics::panel.smooth(x, y,
       col = diagnostic_colors[["indigo"]], col.smooth = diagnostic_colors[["terracotta"]]),
     cook.col = diagnostic_colors[["gold"]])
par(op)
dev.off()

# NHANES has resampled rows while NHANESraw has one row per ID; use both ID
# and survey cycle as the source-audit key and preserve every age-filtered row.
age_nh <- prepared$age_filtered
age_raw <- raw[!is.na(raw$Age) & raw$Age >= 19 & raw$Age <= 40, , drop = FALSE]
key <- function(d) paste(d$ID, d$SurveyYr, sep = "::")
raw_keys <- key(age_raw)
nh_keys <- key(age_nh)
raw_match <- match(nh_keys, raw_keys)
matched <- !is.na(raw_match)
same <- function(a, b) (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & as.character(a) == as.character(b))
days_equal <- rep(NA, nrow(age_nh))
days_equal[matched] <- same(age_nh$PhysActiveDays[matched], age_raw$PhysActiveDays[raw_match[matched]])
audit_rows <- data.frame(ID = age_nh$ID, SurveyYr = age_nh$SurveyYr,
                         matched = matched, PhysActiveDays_equal = days_equal)
write.csv(audit_rows, file.path(out_dir, "source_match_by_row.csv"), row.names = FALSE)

cycle_summary <- do.call(rbind, lapply(split(seq_len(nrow(age_nh)), age_nh$SurveyYr), function(i) {
  m <- matched[i]
  data.frame(SurveyYr = as.character(age_nh$SurveyYr[i[1]]),
             nhanes_rows = length(i), matched_rows = sum(m), failed_rows = sum(!m),
             days_compared = sum(m), days_disagree = sum(m & !days_equal[i]),
             disagreement_proportion = if (sum(m)) sum(m & !days_equal[i]) / sum(m) else NA_real_)
}))
write.csv(cycle_summary, file.path(out_dir, "source_match_by_cycle.csv"), row.names = FALSE)
matched_n <- sum(matched)
days_disagree_n <- sum(matched & !days_equal)
id_key <- paste(age_nh$ID, age_nh$SurveyYr, sep = "::")
ids_with_diff <- unique(id_key[matched & !days_equal])
id_total <- length(unique(id_key[matched]))
cross <- table(NHANES = factor(nhanes_canonical(age_nh$PhysActiveDays[matched]),
                               levels = unique(nhanes_canonical(age_nh$PhysActiveDays[matched]))),
               NHANESraw = factor(nhanes_canonical(age_raw$PhysActiveDays[raw_match[matched]]),
                                  levels = unique(nhanes_canonical(age_raw$PhysActiveDays[matched]))))
write.csv(as.data.frame.matrix(cross), file.path(out_dir, "physactivedays_cross_tab.csv"))

consistency <- lapply(c("PhysActive", "Pulse"), function(v) {
  data.frame(variable = v,
             matching_rows = sum(same(age_nh[[v]][matched], age_raw[[v]][raw_match[matched]])),
             matched_rows = matched_n)
})
write.csv(do.call(rbind, consistency), file.path(out_dir, "source_physactive_pulse_consistency.csv"), row.names = FALSE)

capture.output({
  cat("Phase 1B: NHANES physical activity participation regression\n")
  cat("Complete-case sample:", nrow(df), "(Yes", sum(df$PhysActive == "Yes"),"; No", sum(df$PhysActive == "No"), ")\n")
  cat("Models share the same sample; PhysActive reference: No. BMI and PhysActiveDays do not determine inclusion.\n\n")
  cat("Model summaries and coefficients:\n")
  print(coefficients, row.names = FALSE)
  delta <- mean(df$Pulse[df$PhysActive == "Yes"]) - mean(df$Pulse[df$PhysActive == "No"])
  cat("Model 1 Yes coefficient:", coef(model1)["PhysActiveYes"], "\nTwo-group mean difference:", delta, "\n")
  cat("Model 2 diagnostic thresholds: standardized residual |r| > 3; Cook's distance > 4/n.\n")
  infl <- cooks.distance(model2)
  std <- rstandard(model2)
  cat("Standardized residuals beyond 3:", sum(abs(std) > 3), "\n")
  cat("Cook's distance above 4/n:", sum(infl > 4 / nrow(df)), "\nMaximum Cook's distance:", max(infl), "\n")
  cat("Source key match rows:", matched_n, "of", nrow(age_nh), "; failed:", sum(!matched), "\n")
  cat("PhysActiveDays disagreements:", days_disagree_n, "; proportion of matched rows:", days_disagree_n / matched_n, "\n")
  cat("Affected unique ID-cycle keys:", length(ids_with_diff), "of", id_total,
      "; proportion:", length(ids_with_diff) / id_total, "\n")
  cat("By survey cycle:\n"); print(cycle_summary, row.names = FALSE)
  cat("PhysActive and Pulse source consistency:\n"); print(do.call(rbind, consistency), row.names = FALSE)
  cat("PhysActiveDays complete cross-tab is in physactivedays_cross_tab.csv; <NA> denotes missing.\n")
  cat("Inspect model2-diagnostics.png. No outliers were removed.\n")
}, file = file.path(out_dir, "phase1b-report.txt"))
cat("Wrote Phase 1B outputs to", normalizePath(out_dir), "\n")
