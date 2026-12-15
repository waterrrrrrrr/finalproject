# Phase 1C: frequency, sex interaction, BMI and resampling sensitivity analyses.
root <- if (file.exists("DESCRIPTION")) "." else file.path("..", "..")
source(file.path(root, "R", "nhanes-analysis.R"))
academic_colors <- c(indigo = "#3C405B", terracotta = "#DF7A5E", sage = "#82B29A", gold = "#F2CC8E")
out_dir <- file.path(root, "results", "phase1c")
fig_dir <- file.path(out_dir, "figures")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
nh <- NHANES::NHANES
raw <- NHANES::NHANESraw
prep <- nhanes_prepare_participation(nh)

extract <- function(model, label, term_filter = NULL) {
  s <- summary(model)$coefficients
  ci <- confint(model)
  terms <- rownames(s)
  if (!is.null(term_filter)) terms <- intersect(terms, term_filter)
  data.frame(model = label, term = terms, estimate = s[terms, 1], se = s[terms, 2],
             conf_low = ci[terms, 1], conf_high = ci[terms, 2], p_value = s[terms, 4],
             n = nobs(model), row.names = NULL)
}
valid_days <- function(x) !is.na(x) & x %in% 1:7 & x == floor(x)
same <- function(a, b) (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & as.character(a) == as.character(b))

# Primary frequency analysis: cycle 2009-10, unique IDs and valid activity days.
freq_primary <- prep$unique_id[prep$unique_id$SurveyYr == "2009_10" &
                                 prep$unique_id$PhysActive == "Yes" &
                                 valid_days(prep$unique_id$PhysActiveDays), , drop = FALSE]
freq_vars <- c("Pulse", "PhysActiveDays", "Age", "Sex", "Race1")
freq_primary <- freq_primary[complete.cases(freq_primary[freq_vars]), , drop = FALSE]
freq_primary$Sex <- factor(freq_primary$Sex)
fp1 <- lm(Pulse ~ PhysActiveDays, data = freq_primary)
fp2 <- lm(Pulse ~ PhysActiveDays + Age + Sex + Race1, data = freq_primary)
primary_coefs <- rbind(extract(fp1, "Primary unadjusted", "PhysActiveDays"),
                       extract(fp2, "Primary adjusted", "PhysActiveDays"))
write.csv(primary_coefs, file.path(out_dir, "frequency_primary_coefficients.csv"), row.names = FALSE)

# Verify frequency values against NHANESraw on matched unique ID-cycle keys.
raw_key <- paste(raw$ID, raw$SurveyYr, sep = "::")
primary_key <- paste(freq_primary$ID, freq_primary$SurveyYr, sep = "::")
primary_raw_index <- match(primary_key, raw_key)
primary_source <- data.frame(ID = freq_primary$ID, SurveyYr = freq_primary$SurveyYr,
                             PhysActiveDays_NHANES = freq_primary$PhysActiveDays,
                             PhysActiveDays_NHANESraw = raw$PhysActiveDays[primary_raw_index],
                             matched = !is.na(primary_raw_index),
                             agrees = same(freq_primary$PhysActiveDays,
                                           raw$PhysActiveDays[primary_raw_index]))
write.csv(primary_source, file.path(out_dir, "frequency_primary_source_check.csv"), row.names = FALSE)

# Supplementary analysis attaches a new NHANESraw frequency field to all unique
# eligible research IDs; original PhysActiveDays is retained unchanged.
supp <- prep$unique_id
supp$PhysActiveDays_raw <- raw$PhysActiveDays[match(paste(supp$ID, supp$SurveyYr, sep = "::"), raw_key)]
supp <- supp[supp$PhysActive == "Yes" & valid_days(supp$PhysActiveDays_raw), , drop = FALSE]
supp_vars <- c("Pulse", "PhysActiveDays_raw", "Age", "Sex", "Race1", "SurveyYr")
supp <- supp[complete.cases(supp[supp_vars]), , drop = FALSE]
supp$SurveyYr <- factor(supp$SurveyYr)
fs1 <- lm(Pulse ~ PhysActiveDays_raw + SurveyYr, data = supp)
fs2 <- lm(Pulse ~ PhysActiveDays_raw + Age + Sex + Race1 + SurveyYr, data = supp)
supp_coefs <- rbind(extract(fs1, "Supplementary unadjusted", "PhysActiveDays_raw"),
                    extract(fs2, "Supplementary adjusted", "PhysActiveDays_raw"))
by_cycle <- do.call(rbind, lapply(split(supp, supp$SurveyYr), function(d) {
  m <- lm(Pulse ~ PhysActiveDays_raw + Age + Sex + Race1, data = d)
  extract(m, paste("Supplementary adjusted cycle", as.character(d$SurveyYr[1])), "PhysActiveDays_raw")
}))
write.csv(rbind(supp_coefs, by_cycle), file.path(out_dir, "frequency_supplementary_coefficients.csv"), row.names = FALSE)

# Sex interaction on the Phase 1B analysis population.
part <- prep$unique_id
part <- part[complete.cases(part[c("Pulse", "PhysActive", "Age", "Sex", "Race1")]), , drop = FALSE]
part$PhysActive <- relevel(factor(part$PhysActive), "No")
part$Sex <- relevel(factor(part$Sex), "male")
stopifnot(nrow(part) == 1870)
interaction_model <- lm(Pulse ~ PhysActive * Sex + Age + Race1, data = part)
V <- vcov(interaction_model); b <- coef(interaction_model)
yes_term <- "PhysActiveYes"; interaction_term <- "PhysActiveYes:Sexfemale"
linear_ci <- function(L, label) {
  est <- sum(L * b); se <- sqrt(drop(t(L) %*% V %*% L)); crit <- qt(.975, df.residual(interaction_model))
  data.frame(association = label, estimate = est, se = se, conf_low = est - crit * se,
             conf_high = est + crit * se, p_value = 2 * pt(-abs(est / se), df.residual(interaction_model)))
}
Lm <- setNames(rep(0, length(b)), names(b)); Lm[yes_term] <- 1
Lf <- Lm; Lf[interaction_term] <- 1
sex_effects <- rbind(linear_ci(Lm, "Male activity association"), linear_ci(Lf, "Female activity association"))
int_ci <- confint(interaction_model)[interaction_term, ]
interaction_result <- data.frame(term = interaction_term, estimate = b[interaction_term],
                                 se = sqrt(V[interaction_term, interaction_term]), conf_low = int_ci[1],
                                 conf_high = int_ci[2], p_value = summary(interaction_model)$coefficients[interaction_term, 4])
sex_counts <- as.data.frame(table(Sex = part$Sex, PhysActive = part$PhysActive))
names(sex_counts)[3] <- "n"
write.csv(sex_effects, file.path(out_dir, "sex_interaction_associations.csv"), row.names = FALSE)
write.csv(interaction_result, file.path(out_dir, "sex_interaction_coefficient.csv"), row.names = FALSE)
write.csv(sex_counts, file.path(out_dir, "sex_activity_group_counts.csv"), row.names = FALSE)

# BMI complete-case comparison on one common sample.
bmi_df <- part[!is.na(part$BMI), , drop = FALSE]
bmi_base <- lm(Pulse ~ PhysActive + Age + Sex + Race1, data = bmi_df)
bmi_adjusted <- lm(Pulse ~ PhysActive + Age + Sex + Race1 + BMI, data = bmi_df)
bmi_coefs <- rbind(extract(bmi_base, "BMI complete-case demographic model", "PhysActiveYes"),
                   extract(bmi_adjusted, "BMI-adjusted model", "PhysActiveYes"))
write.csv(bmi_coefs, file.path(out_dir, "bmi_sensitivity_coefficients.csv"), row.names = FALSE)

# Resampling sensitivity; point estimates only because repeated records are
# dependent and no cluster-robust dependency is part of the project setup.
resampled <- prep$age_filtered
resampled <- resampled[complete.cases(resampled[c("Pulse", "PhysActive", "Age", "Sex", "Race1")]), , drop = FALSE]
resampled$PhysActive <- relevel(factor(resampled$PhysActive), "No")
resampled_model <- lm(Pulse ~ PhysActive + Age + Sex + Race1, data = resampled)
unique_model <- lm(Pulse ~ PhysActive + Age + Sex + Race1, data = part)
png(file.path(fig_dir, "model-diagnostics.png"), width = 1280, height = 1280, res = 160)
oldpar <- par(mfrow = c(2, 2), mar = c(4, 4, 2, 1), oma = c(0, 0, 0, 0),
              cex = .82, mgp = c(2.1, .65, 0))
plot(unique_model, which = c(1, 2, 3, 4), sub.caption = "", id.n = 3, cex.id = .42,
     col = academic_colors[["indigo"]],
     panel = function(x, y, ...) graphics::panel.smooth(x, y,
       col = academic_colors[["indigo"]], col.smooth = academic_colors[["terracotta"]]),
     cook.col = academic_colors[["gold"]])
par(oldpar)
dev.off()
resampling <- data.frame(model = c("Unique ID adjusted", "Original resampled records adjusted"),
                         estimate = c(coef(unique_model)["PhysActiveYes"], coef(resampled_model)["PhysActiveYes"]),
                         records = c(nrow(part), nrow(resampled)),
                         unique_IDs = c(length(unique(part$ID)), length(unique(resampled$ID))))
write.csv(resampling, file.path(out_dir, "resampling_sensitivity.csv"), row.names = FALSE)

# Unified effect comparison; only show intervals where OLS independent-record
# inference is considered meaningful for the stated analysis.
base_main <- lm(Pulse ~ PhysActive, data = part)
comparison <- rbind(extract(base_main, "Unadjusted", "PhysActiveYes"),
                    extract(unique_model, "Demographically adjusted", "PhysActiveYes"),
                    extract(bmi_base, "BMI complete-case adjusted", "PhysActiveYes"),
                    extract(bmi_adjusted, "BMI-adjusted", "PhysActiveYes"))
comparison$model <- factor(comparison$model, levels = rev(c("Unadjusted", "Demographically adjusted", "BMI complete-case adjusted", "BMI-adjusted", "Original resampled-record model")))
comparison$sample_label <- paste0("N=", comparison$n)
resample_point <- data.frame(model = factor("Original resampled-record model", levels = levels(comparison$model)),
                             term = "PhysActiveYes", estimate = coef(resampled_model)["PhysActiveYes"],
                             se = NA_real_, conf_low = NA_real_, conf_high = NA_real_, p_value = NA_real_,
                             n = nrow(resampled), sample_label = paste0("records=", nrow(resampled)))
comparison_plot_data <- rbind(comparison, resample_point)
comparison_plot_data$category <- ifelse(grepl("BMI", comparison_plot_data$model), "BMI sensitivity",
  ifelse(grepl("resampled", comparison_plot_data$model), "Resampling sensitivity", "Participation models"))
comparison_plot_data$inference <- ifelse(is.na(comparison_plot_data$conf_low), "Point estimate only", "Estimate with 95% CI")
write.csv(comparison_plot_data, file.path(out_dir, "coefficient_comparison.csv"), row.names = FALSE)
ggplot2::ggsave(file.path(fig_dir, "coefficient-comparison.png"),
  ggplot2::ggplot(comparison_plot_data, ggplot2::aes(x = estimate, y = model)) +
    ggplot2::geom_vline(xintercept = 0, linetype = 2, color = "grey50") +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = conf_low, xmax = conf_high, color = category), width = .18, orientation = "y", na.rm = TRUE) +
    ggplot2::geom_point(ggplot2::aes(color = category, shape = inference), size = 2.5) +
    ggplot2::geom_text(ggplot2::aes(label = sample_label), nudge_y = .22, size = 3, color = "#252525") +
    ggplot2::scale_color_manual(values = c("Participation models" = academic_colors[["indigo"]],
      "BMI sensitivity" = academic_colors[["terracotta"]], "Resampling sensitivity" = academic_colors[["gold"]])) +
    ggplot2::scale_shape_manual(values = c("Estimate with 95% CI" = 16, "Point estimate only" = 17)) +
    ggplot2::labs(x = "PhysActive Yes vs No coefficient (Pulse bpm)", y = NULL,
                  title = "Adjusted and sensitivity model comparisons", color = "Analysis", shape = "Inference") + nhanes_plot_theme(),
  width = 9, height = 5.5, dpi = 160)

# Mean Pulse by valid activity-day count, with group counts shown in labels.
means <- function(d, variable, analysis) {
  days <- d[[variable]]
  do.call(rbind, lapply(1:7, function(k) {
    y <- d$Pulse[days == k]
    data.frame(analysis = analysis, days = k, n = length(y), mean_pulse = mean(y))
  }))
}
mean_data <- rbind(means(freq_primary, "Primary 2009-10 NHANES days", "primary"),
                   means(supp, "Supplementary NHANESraw days", "supplementary"))
mean_data$mean_pulse[mean_data$n == 0] <- NA_real_
write.csv(mean_data, file.path(out_dir, "pulse_by_frequency_means.csv"), row.names = FALSE)
primary_frequency_summary <- nhanes_frequency_summary(freq_primary)
frequency_plot <- nhanes_plot_frequency(primary_frequency_summary)
ggplot2::ggsave(file.path(fig_dir, "pulse-by-frequency.png"), frequency_plot,
                width = 8.5, height = 5, dpi = 160)
site_image_dir <- file.path(root, "docs", "images")
dir.create(site_image_dir, recursive = TRUE, showWarnings = FALSE)
ggplot2::ggsave(file.path(site_image_dir, "homepage-nhanes-frequency.png"), frequency_plot,
                width = 8.5, height = 5, dpi = 160)

# Adjusted sex-specific means and contrasts derived from the fitted interaction.
newdat <- expand.grid(PhysActive = levels(part$PhysActive), Sex = levels(part$Sex),
                      Age = mean(part$Age), Race1 = levels(factor(part$Race1))[1])
newdat$PhysActive <- factor(newdat$PhysActive, levels = levels(part$PhysActive))
newdat$Sex <- factor(newdat$Sex, levels = levels(part$Sex))
newdat$Race1 <- factor(newdat$Race1, levels = levels(factor(part$Race1)))
newdat$adjusted_mean <- predict(interaction_model, newdata = newdat)
sex_plot <- data.frame(Sex = c("male", "female"), estimate = sex_effects$estimate,
                       low = sex_effects$conf_low, high = sex_effects$conf_high)
ggplot2::ggsave(file.path(fig_dir, "sex-specific-association.png"),
  ggplot2::ggplot(sex_plot, ggplot2::aes(x = estimate, y = Sex, color = Sex)) +
    ggplot2::geom_vline(xintercept = 0, linetype = 2, color = "grey50") +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = low, xmax = high), width = .18, orientation = "y") +
    ggplot2::geom_point(size = 2.5) + ggplot2::scale_color_manual(values = c(male = academic_colors[["indigo"]], female = academic_colors[["terracotta"]])) +
    ggplot2::labs(x = "Adjusted activity association (Pulse bpm)", y = NULL, color = "Subgroup") +
    nhanes_plot_theme(), width = 7, height = 4.5, dpi = 160)

capture.output({
  cat("Phase 1C NHANES analyses\n\n")
  cat("Frequency primary sample:", nrow(freq_primary), "; missingness before complete case among valid-day active participants:\n")
  print(nhanes_missingness(prep$unique_id[prep$unique_id$SurveyYr == "2009_10" & prep$unique_id$PhysActive == "Yes" & valid_days(prep$unique_id$PhysActiveDays), ], freq_vars), row.names = FALSE)
  cat("Primary frequency estimates:\n"); print(primary_coefs, row.names = FALSE)
  cat("Primary frequency source matched:", sum(primary_source$matched), "; agrees:", sum(primary_source$agrees, na.rm = TRUE), "of", sum(primary_source$matched), "\n")
  supplement_candidates <- prep$unique_id[prep$unique_id$PhysActive == "Yes", , drop = FALSE]
  supplement_candidates$PhysActiveDays_raw <- raw$PhysActiveDays[match(paste(supplement_candidates$ID, supplement_candidates$SurveyYr, sep = "::"), raw_key)]
supplement_candidates$raw_matched <- !is.na(match(paste(supplement_candidates$ID, supplement_candidates$SurveyYr, sep = "::"), raw_key))
supplement_candidates$valid_days <- valid_days(supplement_candidates$PhysActiveDays_raw)
supplement_candidates$pulse_complete <- !is.na(supplement_candidates$Pulse)
supplement_selection <- do.call(rbind, lapply(split(supplement_candidates, supplement_candidates$SurveyYr), function(d) {
  data.frame(SurveyYr = as.character(d$SurveyYr[1]), active_unique_IDs = nrow(d),
             raw_matched = sum(d$raw_matched), raw_days_missing = sum(is.na(d$PhysActiveDays_raw)),
             raw_days_invalid = sum(!is.na(d$PhysActiveDays_raw) & !d$valid_days),
             raw_days_valid = sum(d$valid_days), pulse_missing = sum(is.na(d$Pulse)),
             final_complete_cases = sum(d$valid_days & d$pulse_complete &
               complete.cases(d[c("Age", "Sex", "Race1")])), row.names = NULL)
}))
write.csv(supplement_selection, file.path(out_dir, "frequency_supplementary_sample_selection.csv"), row.names = FALSE)
  cat("Supplementary active unique-ID candidates:", nrow(supplement_candidates), "; missing raw activity days:", sum(is.na(supplement_candidates$PhysActiveDays_raw)),
      "; invalid nonmissing days:", sum(!is.na(supplement_candidates$PhysActiveDays_raw) & !valid_days(supplement_candidates$PhysActiveDays_raw)),
      "; excluded for incomplete model variables after valid-day restriction:", sum(valid_days(supplement_candidates$PhysActiveDays_raw)) - nrow(supp), "\n")
  cat("Supplementary sample selection by survey cycle:\n"); print(supplement_selection, row.names = FALSE)
  cat("NHANESraw is curated teaching data and has not been fully validated against original CDC questionnaire records; supplementary estimates are exploratory.\n")
  cat("Supplementary frequency estimates including cycle-specific adjusted associations:\n"); print(rbind(supp_coefs, by_cycle), row.names = FALSE)
  cat("\nSex interaction group counts:\n"); print(sex_counts, row.names = FALSE)
  cat("Male and female activity associations (female uses covariance-matrix linear combination):\n"); print(sex_effects, row.names = FALSE)
  cat("Interaction coefficient:\n"); print(interaction_result, row.names = FALSE)
  cat("\nBMI complete-case sample:", nrow(bmi_df), "; BMI missing among Phase 1B sample:", nrow(part) - nrow(bmi_df), "\n")
  print(bmi_coefs, row.names = FALSE)
  cat("BMI is not assigned a causal role; cross-sectional data cannot establish whether it is a confounder or mediator.\n")
  cat("\nResampling comparison (point estimates only):\n"); print(resampling, row.names = FALSE)
  cat("Repeated rows violate the ordinary OLS independent-record assumption; no independent-sample p-values or intervals are reported for resampling model.\n")
  cat("\nCoefficient comparison:\n"); print(comparison_plot_data, row.names = FALSE)
}, file = file.path(out_dir, "phase1c-report.txt"))
cat("Wrote Phase 1C outputs to", normalizePath(out_dir), "\n")
