# Physical Activity and Pulse Rate in Young Adults

Code

``` r
# Load the installed package namespace for package vignette builds; when rendering
# directly from a source checkout, load the same helper definitions from R/.
if (file.exists("R/nhanes-analysis.R")) {
  source("R/nhanes-analysis.R")
} else if (file.exists("../R/nhanes-analysis.R")) {
  source("../R/nhanes-analysis.R")
} else {
  library(finalproject)
  ns <- asNamespace("finalproject")
  nhanes_prepare_participation <- get("nhanes_prepare_participation", ns)
  nhanes_physactive_days_conflicts <- get("nhanes_physactive_days_conflicts", ns)
  nhanes_grouped_numeric_summary <- get("nhanes_grouped_numeric_summary", ns)
  nhanes_grouped_counts <- get("nhanes_grouped_counts", ns)
  nhanes_plot_theme <- get("nhanes_plot_theme", ns)
  nhanes_frequency_summary <- get("nhanes_frequency_summary", ns)
  nhanes_plot_frequency <- get("nhanes_plot_frequency", ns)
}
nhanes <- NHANES::NHANES
nhanes_raw <- NHANES::NHANESraw
prep <- nhanes_prepare_participation(nhanes)
age_rows <- prep$age_filtered
unique_rows <- prep$unique_id
conflicts <- nhanes_physactive_days_conflicts(nhanes, nhanes_raw)
main <- unique_rows[complete.cases(unique_rows[c("Pulse", "PhysActive", "Age", "Sex", "Race1")]), , drop = FALSE]
rownames(main) <- NULL
main$PhysActive <- relevel(factor(main$PhysActive), "No")
m_unadj <- lm(Pulse ~ PhysActive, main)
m_adj <- lm(Pulse ~ PhysActive + Age + Sex + Race1, main)

key_nh <- paste(age_rows$ID, age_rows$SurveyYr, sep = "::")
key_raw <- paste(nhanes_raw$ID, nhanes_raw$SurveyYr, sep = "::")
raw_i <- match(key_nh, key_raw)
matched <- !is.na(raw_i)
same_value <- function(x, y) (is.na(x) & is.na(y)) | (!is.na(x) & !is.na(y) & as.character(x) == as.character(y))
audit <- data.frame(SurveyYr = age_rows$SurveyYr, matched = matched,
                    days_equal = NA)
audit$days_equal[matched] <- same_value(age_rows$PhysActiveDays[matched], nhanes_raw$PhysActiveDays[raw_i[matched]])
audit$PhysActive <- age_rows$PhysActive
audit$days_missing <- is.na(age_rows$PhysActiveDays)
audit$days_disagree <- matched & !audit$days_equal
audit_cycle <- do.call(rbind, lapply(split(audit, audit$SurveyYr), function(d) {
  data.frame(SurveyYr = as.character(d$SurveyYr[1]), records = nrow(d), matched_rows = sum(d$matched),
             failed_rows = sum(!d$matched), disagreement_rows = sum(d$matched & !d$days_equal),
             disagreement_proportion = sum(d$matched & !d$days_equal) / sum(d$matched))
}))
audit_group <- aggregate(cbind(records = rep(1, nrow(audit)), missing_rows = as.integer(audit$days_missing),
                               discordant_rows = as.integer(audit$days_disagree)) ~ SurveyYr + PhysActive,
                         data = audit, FUN = sum)
audit_group$missing_proportion <- audit_group$missing_rows / audit_group$records
audit_group$discordance_proportion <- audit_group$discordant_rows / audit_group$records
affected_ids <- length(unique(age_rows$ID[audit$days_disagree]))
age_unique_ids <- length(unique(age_rows$ID))

days_valid <- function(x) !is.na(x) & x %in% 1:7 & x == floor(x)
raw_index <- match(paste(unique_rows$ID, unique_rows$SurveyYr, sep = "::"), key_raw)
freq_supp_data <- unique_rows
freq_supp_data$PhysActiveDays_raw <- nhanes_raw$PhysActiveDays[raw_index]
supp_candidate <- freq_supp_data[freq_supp_data$PhysActive == "Yes", ]
freq_supp <- freq_supp_data[freq_supp_data$PhysActive == "Yes" & days_valid(freq_supp_data$PhysActiveDays_raw), ]
freq_supp <- freq_supp[complete.cases(freq_supp[c("Pulse", "PhysActiveDays_raw", "Age", "Sex", "Race1", "SurveyYr")]), ]
freq_supp$SurveyYr <- factor(freq_supp$SurveyYr)
freq_supp_adj <- lm(Pulse ~ PhysActiveDays_raw + Age + Sex + Race1 + SurveyYr, freq_supp)
cycle_models <- lapply(split(freq_supp, freq_supp$SurveyYr), function(d) lm(Pulse ~ PhysActiveDays_raw + Age + Sex + Race1, d))
freq_primary <- unique_rows[unique_rows$SurveyYr == "2009_10" & unique_rows$PhysActive == "Yes" & days_valid(unique_rows$PhysActiveDays), ]
freq_primary <- freq_primary[complete.cases(freq_primary[c("Pulse", "PhysActiveDays", "Age", "Sex", "Race1")]), ]
freq_unadj <- lm(Pulse ~ PhysActiveDays, freq_primary)
freq_adj <- lm(Pulse ~ PhysActiveDays + Age + Sex + Race1, freq_primary)
frequency_results <- rbind(
  data.frame(Analysis = "Primary unadjusted", term = "Days", estimate = coef(freq_unadj)[2],
             se = summary(freq_unadj)$coefficients[2, 2], conf_low = confint(freq_unadj)[2, 1], conf_high = confint(freq_unadj)[2, 2], p_value = summary(freq_unadj)$coefficients[2, 4], n = nobs(freq_unadj)),
  data.frame(Analysis = "Primary adjusted", term = "Days", estimate = coef(freq_adj)["PhysActiveDays"],
             se = summary(freq_adj)$coefficients["PhysActiveDays", 2], conf_low = confint(freq_adj)["PhysActiveDays", 1], conf_high = confint(freq_adj)["PhysActiveDays", 2], p_value = summary(freq_adj)$coefficients["PhysActiveDays", 4], n = nobs(freq_adj)),
  data.frame(Analysis = "NHANESraw exploratory adjusted", term = "Days", estimate = coef(freq_supp_adj)["PhysActiveDays_raw"],
             se = summary(freq_supp_adj)$coefficients["PhysActiveDays_raw", 2], conf_low = confint(freq_supp_adj)["PhysActiveDays_raw", 1], conf_high = confint(freq_supp_adj)["PhysActiveDays_raw", 2], p_value = summary(freq_supp_adj)$coefficients["PhysActiveDays_raw", 4], n = nobs(freq_supp_adj)),
  do.call(rbind, lapply(names(cycle_models), function(cy) {
    mm <- cycle_models[[cy]]; term <- "PhysActiveDays_raw"
    data.frame(Analysis = paste("Cycle-specific", cy), term = "Days", estimate = coef(mm)[term],
               se = summary(mm)$coefficients[term, 2], conf_low = confint(mm)[term, 1], conf_high = confint(mm)[term, 2], p_value = summary(mm)$coefficients[term, 4], n = nobs(mm))
  }))
)
frequency_results <- frequency_results[, c("Analysis", "n", "estimate", "se", "conf_low", "conf_high", "p_value")]
regression_display <- function(x, term_label = NULL, estimate_unit = "bpm") {
  out <- x
  nms <- names(out)
  names(out)[nms == "Analysis"] <- "Analysis"
  names(out)[nms == "Model"] <- "Model"
  names(out)[nms == "n"] <- "N participants"
  names(out)[nms == "estimate"] <- paste0("Estimate (", estimate_unit, ")")
  names(out)[nms == "se"] <- "Standard error"
  if (all(c("conf_low", "conf_high") %in% names(out))) {
    out[["95% CI"]] <- sprintf("[%.3f, %.3f]", out$conf_low, out$conf_high)
    out[c("conf_low", "conf_high")] <- NULL
  }
  names(out)[names(out) == "p_value"] <- "P-value"
  if ("P-value" %in% names(out)) out[["P-value"]] <- fmt_p(as.numeric(out[["P-value"]]))
  # Each table summarizes the same exposure contrast across its model rows;
  # keep that contrast in the caption rather than repeating a wide column.
  if (!is.null(term_label) && "term" %in% names(out)) out$term <- term_label
  if ("term" %in% names(out)) out$term <- NULL
  out
}
fmt_p <- function(x) ifelse(x < .001, formatC(x, format = "e", digits = 2), sprintf("%.3f", x))
freq_selection <- do.call(rbind, lapply(split(supp_candidate, supp_candidate$SurveyYr), function(d) {
  raw_match <- !is.na(match(paste(d$ID, d$SurveyYr, sep = "::"), key_raw))
  matched_data <- d[raw_match, , drop = FALSE]
  valid <- days_valid(matched_data$PhysActiveDays_raw)
  data.frame(SurveyYr = as.character(d$SurveyYr[1]), active_unique_IDs = nrow(d),
             raw_matched = nrow(matched_data), raw_unmatched = sum(!raw_match),
             raw_days_missing = sum(is.na(matched_data$PhysActiveDays_raw)),
             raw_days_invalid = sum(!is.na(matched_data$PhysActiveDays_raw) & !valid), raw_days_valid = sum(valid),
             pulse_missing = sum(is.na(matched_data$Pulse)),
             final_complete_cases = sum(valid & complete.cases(matched_data[c("Pulse", "Age", "Sex", "Race1")])))
}))

part <- main
part$Sex <- relevel(factor(part$Sex), "male")
interaction_model <- lm(Pulse ~ PhysActive * Sex + Age + Race1, part)
bb <- coef(interaction_model); vv <- vcov(interaction_model); df_res <- df.residual(interaction_model)
linear_effect <- function(terms) {
  L <- setNames(rep(0, length(bb)), names(bb)); L[terms] <- 1
  est <- sum(L * bb); se <- sqrt(drop(t(L) %*% vv %*% L)); crit <- qt(.975, df_res)
  c(estimate = est, se = se, conf_low = est-crit*se, conf_high = est+crit*se, p_value = 2*pt(-abs(est/se), df_res))
}
sex_effects <- rbind(Male = linear_effect("PhysActiveYes"), Female = linear_effect(c("PhysActiveYes", "PhysActiveYes:Sexfemale")))
interaction_result <- data.frame(estimate = bb["PhysActiveYes:Sexfemale"], conf_low = confint(interaction_model)["PhysActiveYes:Sexfemale", 1], conf_high = confint(interaction_model)["PhysActiveYes:Sexfemale", 2], p_value = summary(interaction_model)$coefficients["PhysActiveYes:Sexfemale", 4])
interaction_result$se <- sqrt(vv["PhysActiveYes:Sexfemale", "PhysActiveYes:Sexfemale"])
interaction_result$n <- nrow(part)
sex_table <- data.frame(Sex = rownames(sex_effects), sex_effects,
                        `Subgroup N` = c(sum(part$Sex == "male"), sum(part$Sex == "female")),
                        `Interaction model N` = nrow(part), row.names = NULL, check.names = FALSE)
sex_counts <- as.data.frame(table(Sex = part$Sex, PhysActive = part$PhysActive)); names(sex_counts)[3] <- "n"

bmi_data <- part[!is.na(part$BMI), ]
bmi_base <- lm(Pulse ~ PhysActive + Age + Sex + Race1, bmi_data)
bmi_model <- lm(Pulse ~ PhysActive + Age + Sex + Race1 + BMI, bmi_data)
model_row <- function(model, label, term) {
  s <- summary(model)$coefficients; ci <- confint(model)[term, ]
  data.frame(Model = label, n = nobs(model), estimate = s[term, 1], se = s[term, 2], conf_low = ci[1], conf_high = ci[2], p_value = s[term, 4])
}
main_regression <- rbind(model_row(m_unadj, "Unadjusted", "PhysActiveYes"), model_row(m_adj, "Demographically adjusted", "PhysActiveYes"))
main_regression$term <- "Active vs inactive"
bmi_coefficients <- rbind(model_row(bmi_base, "BMI-complete demographic model", "PhysActiveYes"), model_row(bmi_model, "BMI-adjusted model", "PhysActiveYes"))
bmi_coefficients$term <- "Active vs inactive"
resampled <- age_rows[complete.cases(age_rows[c("Pulse", "PhysActive", "Age", "Sex", "Race1")]), ]
resampled$PhysActive <- relevel(factor(resampled$PhysActive), "No")
resampled_model <- lm(Pulse ~ PhysActive + Age + Sex + Race1, resampled)
resampling <- data.frame(Model = c("Unique-ID adjusted model", "Original resampled-record adjusted model"),
                         Records = c(nrow(main), nrow(resampled)),
                         `Unique participant IDs` = c(length(unique(main$ID)), length(unique(resampled$ID))),
                         Estimate = c(coef(m_adj)["PhysActiveYes"], coef(resampled_model)["PhysActiveYes"]),
                         check.names = FALSE)

characteristics <- nhanes_grouped_numeric_summary(unique_rows)
categorical_characteristics <- nhanes_grouped_counts(unique_rows)
academic_colors <- c(cream = "#F4F1DE", terracotta = "#DF7A5E", indigo = "#3C405B",
                     sage = "#82B29A", gold = "#F2CC8E")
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
fmt_mean_sd <- function(x, digits = 1) if (!length(x)) "—" else sprintf(paste0("%.", digits, "f (%.", digits, "f)"), mean(x, na.rm = TRUE), sd(x, na.rm = TRUE))
fmt_n_pct <- function(n, denom) sprintf("%d (%.1f%%)", n, 100 * n / denom)
make_characteristic_table <- function(d) {
  groups <- c("No", "Yes")
  col <- lapply(groups, function(g) {
    x <- d[d$PhysActive == g, , drop = FALSE]; N <- nrow(x)
    vals <- c(paste0("N = ", N), fmt_mean_sd(x$Age),
      fmt_n_pct(sum(x$Sex == "female"), N), fmt_n_pct(sum(x$Sex == "male"), N),
      vapply(levels(d$Race1), function(z) fmt_n_pct(sum(x$Race1 == z), N), character(1)),
      paste0(fmt_mean_sd(x$BMI), "; available n = ", sum(!is.na(x$BMI)), "; missing n = ", sum(is.na(x$BMI))),
      paste0(fmt_mean_sd(x$Pulse), "; available n = ", sum(!is.na(x$Pulse)), "; missing n = ", sum(is.na(x$Pulse))))
    vals
  })
  labels <- c("Participants", "Age, mean (SD)", "Female, n (%)", "Male, n (%)",
              paste0("Race/ethnicity: ", levels(d$Race1)), "BMI, mean (SD); available and missing n",
              "Measured pulse, mean (SD); available and missing n")
  data.frame(Characteristic = labels, Inactive = col[[1]], Active = col[[2]], check.names = FALSE)
}
table1 <- make_characteristic_table(unique_rows)
hist_plot <- ggplot2::ggplot(main, ggplot2::aes(Pulse)) + ggplot2::geom_histogram(bins = 30, fill = academic_colors[["sage"]], color = "white") + ggplot2::labs(x = "Measured pulse (beats per minute)", y = "Participants") + academic_theme()
activity_plot <- ggplot2::ggplot(main, ggplot2::aes(PhysActive, Pulse, fill = PhysActive)) + ggplot2::geom_boxplot(show.legend = FALSE) + ggplot2::scale_fill_manual(values = c(No = academic_colors[["gold"]], Yes = academic_colors[["sage"]])) + ggplot2::scale_x_discrete(labels = c(No = "Inactive", Yes = "Active")) + ggplot2::labs(x = "Physical activity participation", y = "Measured pulse (beats per minute)") + academic_theme()
freq_plot_data <- nhanes_frequency_summary(freq_primary)
frequency_plot <- nhanes_plot_frequency(freq_plot_data)
sex_table$Sex <- factor(tolower(sex_table$Sex), levels = c("male", "female"))
sex_labels <- c(male = paste0("Male (N=", sex_table$`Subgroup N`[sex_table$Sex == "male"], ")"),
                female = paste0("Female (N=", sex_table$`Subgroup N`[sex_table$Sex == "female"], ")"))
sex_plot <- ggplot2::ggplot(sex_table, ggplot2::aes(estimate, Sex)) +
  ggplot2::geom_vline(xintercept = 0, linetype = 2, color = "grey50") +
  ggplot2::geom_errorbar(ggplot2::aes(xmin = conf_low, xmax = conf_high), width = .18,
                         orientation = "y", color = academic_colors[["indigo"]]) +
  ggplot2::geom_point(size = 2.5, color = academic_colors[["indigo"]]) +
  ggplot2::scale_y_discrete(labels = sex_labels) +
  ggplot2::labs(x = "Adjusted activity association (bpm)", y = NULL) +
  academic_theme() + ggplot2::theme(legend.position = "none", panel.grid.major.y = ggplot2::element_blank())
comparison_data <- rbind(
  data.frame(model="Unadjusted", estimate=coef(m_unadj)["PhysActiveYes"], conf_low=confint(m_unadj)["PhysActiveYes",1], conf_high=confint(m_unadj)["PhysActiveYes",2], n=nobs(m_unadj)),
  data.frame(model="Demographically adjusted", estimate=coef(m_adj)["PhysActiveYes"], conf_low=confint(m_adj)["PhysActiveYes",1], conf_high=confint(m_adj)["PhysActiveYes",2], n=nobs(m_adj)),
  data.frame(model="BMI complete-case adjusted", estimate=coef(bmi_base)["PhysActiveYes"], conf_low=confint(bmi_base)["PhysActiveYes",1], conf_high=confint(bmi_base)["PhysActiveYes",2], n=nobs(bmi_base)),
  data.frame(model="BMI-adjusted model", estimate=coef(bmi_model)["PhysActiveYes"], conf_low=confint(bmi_model)["PhysActiveYes",1], conf_high=confint(bmi_model)["PhysActiveYes",2], n=nobs(bmi_model)),
  data.frame(model="Original resampled-record model", estimate=coef(resampled_model)["PhysActiveYes"], conf_low=NA, conf_high=NA, n=nobs(resampled_model)))
comparison_data$model <- factor(comparison_data$model, levels=rev(c("Unadjusted", "Demographically adjusted", "BMI complete-case adjusted", "BMI-adjusted model", "Original resampled-record model")))
comparison_data$category <- ifelse(grepl("BMI", comparison_data$model), "BMI sensitivity",
  ifelse(grepl("resampled", comparison_data$model), "Resampling sensitivity", "Participation models"))
comparison_data$inference <- ifelse(is.na(comparison_data$conf_low), "Point estimate only", "Estimate with 95% CI")
comparison_plot <- ggplot2::ggplot(comparison_data, ggplot2::aes(estimate, model)) + ggplot2::geom_vline(xintercept = 0, linetype = 2, color = "grey50") + ggplot2::geom_errorbar(ggplot2::aes(xmin = conf_low, xmax = conf_high, color = category), width = .18, orientation = "y", na.rm = TRUE) + ggplot2::geom_point(ggplot2::aes(color = category, shape = inference), size = 2.5) + ggplot2::geom_text(ggplot2::aes(label = ifelse(model == "Original resampled-record model", paste0("records=", n), paste0("N=", n))), nudge_y = .22, size = 3, color = "#252525") + ggplot2::scale_color_manual(values = c("Participation models" = academic_colors[["indigo"]], "BMI sensitivity" = academic_colors[["terracotta"]], "Resampling sensitivity" = academic_colors[["gold"]])) + ggplot2::scale_shape_manual(values = c("Estimate with 95% CI" = 16, "Point estimate only" = 17)) + ggplot2::labs(x = "Active vs inactive coefficient (measured pulse bpm)", y = NULL, color = "Analysis", shape = "Inference") + academic_theme()
```

## Abstract

Physical activity may be associated with cardiovascular fitness,
including resting pulse rate. This study examined cross-sectional
associations between physical activity participation, weekly activity
frequency, and measured pulse among adults aged 19–40 in NHANES teaching
datasets for 2009–2010 and 2011–2012. The primary participation analysis
included 1870 unique participants. Active participants had a
demographically adjusted mean measured pulse 3.04 bpm lower than
inactive participants (95% confidence interval \[CI\] \[-4.12, -1.97\]).
Among 571 active participants in the 2009–2010 frequency analysis, each
additional reported activity day was associated with 0.63 bpm lower
measured pulse on average (95% CI \[-1.13, -0.13\]). A broad
activity-day discrepancy in 2011–2012 led us to restrict the primary
frequency analysis to 2009–2010. The cross-sectional design,
self-report, data limitations, and possible residual confounding
preclude causal conclusions.

## 1 Motivation: Physical Activity and Cardiovascular Health

### 1.1 Scientific Background

Regular exercise can improve cardiorespiratory fitness, and a systematic
review of intervention studies found that exercise training can reduce
resting heart rate ([Reimers et al. 2018](#ref-reimers2018)). Physical
activity is also a central component of cardiovascular health guidance
([American Heart Association, n.d.](#ref-aha_activity)). Measured pulse
is not a comprehensive measure of cardiovascular health, but it provides
a physiological outcome for examining activity patterns in a population
dataset.

### 1.2 Research Objectives

The primary question is whether self-reported participation in physical
activity is associated with measured pulse among adults aged 19–40.
Secondary questions examine whether the number of activity days per week
is associated with measured pulse among active participants and whether
the participation association differs by sex. BMI adjustment and use of
the original resampled records are treated as sensitivity analyses
rather than attempts to identify causal pathways.

## 2 Data: Sources and Study Population

### 2.1 Data Provenance

The analysis uses the `NHANES` and `NHANESraw` datasets distributed with
the educational R package `NHANES` (installed version 2.1.4) ([Pruim
2026](#ref-nhanes_package)). The teaching data cover the 2009–2010 and
2011–2012 National Health and Nutrition Examination Survey cycles.
`NHANES` contains 10000 resampled teaching records, while `NHANESraw`
contains 20293 records with unique IDs in the package. The package
describes these data as derived from NHANES and adapted for educational
use. This observational analysis does not independently validate the
package files against the [CDC NHANES source
documentation](https://www.cdc.gov/nchs/nhanes/index.html). The cleaned
teaching sample is not treated as a nationally representative analytic
sample.

### 2.2 Population Selection

Eligible records were ages 19 through 40 inclusive. The unit of analysis
for the main participation models is a unique participant ID after
checking repeated records for consistency in the study variables. The
frequency analysis is restricted to active participants with valid
activity-day responses. The primary frequency analysis uses 2009–2010
only; a separate exploratory analysis uses frequency values matched from
`NHANESraw` across both cycles.

### 2.3 Variable Definitions

Code

``` r
variable_definitions <- data.frame(
  Role = c("Exposure", "Exposure", "Outcome", "Covariates", "Sensitivity covariate"),
  `Dataset field` = c("PhysActive", "PhysActiveDays", "Pulse", "Age, Sex, Race1", "BMI"),
  Definition = c(
    "Self-reported participation in moderate- or vigorous-intensity activity (Yes/No).",
    "Reported activity days per week; valid values are integers 1–7.",
    "Measured pulse rate in beats per minute.",
    "Age in years, sex, and race/ethnicity as recorded in the teaching data.",
    "Body mass index; added only in a complete-case sensitivity analysis."
  ), check.names = FALSE
)
knitr::kable(variable_definitions, row.names = FALSE)
```

| Role | Dataset field | Definition |
|:---|:---|:---|
| Exposure | PhysActive | Self-reported participation in moderate- or vigorous-intensity activity (Yes/No). |
| Exposure | PhysActiveDays | Reported activity days per week; valid values are integers 1–7. |
| Outcome | Pulse | Measured pulse rate in beats per minute. |
| Covariates | Age, Sex, Race1 | Age in years, sex, and race/ethnicity as recorded in the teaching data. |
| Sensitivity covariate | BMI | Body mass index; added only in a complete-case sensitivity analysis. |

Table 1: Study variables and operational definitions.

## 3 Reliability: Establishing Data Integrity

### 3.1 Duplicate Participant IDs

The source contains 10000 rows. Age restriction yields 2983 records
representing 1968 unique IDs. Repeated records were checked before
deduplication. Missingness was treated as a distinct value in
consistency checks, and no inconsistencies were found in Age, Sex,
Race1, SurveyYr, PhysActive, Pulse, or BMI. PhysActiveDays was not used
to select the participation cohort because it has duplicate-ID
disagreements.

Code

``` r
cohort_flow <- data.frame(
  `Selection stage` = c("Teaching records", "Age 19–40 records", "Unique IDs in age range", "Complete-case participation sample", "Active participants", "Inactive participants"),
  `Records or participants` = c(nrow(nhanes), nrow(age_rows), length(unique(age_rows$ID)), nrow(main), sum(main$PhysActive == "Yes"), sum(main$PhysActive == "No")),
  check.names = FALSE
)
knitr::kable(cohort_flow, row.names = FALSE)
```

| Selection stage                    | Records or participants |
|:-----------------------------------|------------------------:|
| Teaching records                   |                   10000 |
| Age 19–40 records                  |                    2983 |
| Unique IDs in age range            |                    1968 |
| Complete-case participation sample |                    1870 |
| Active participants                |                    1125 |
| Inactive participants              |                     745 |

Table 2: Participant counts from the teaching records to the primary
participation sample.

### 3.2 Activity Frequency Discrepancies

Among repeated IDs in the age-eligible NHANES records, 101 had multiple
distinct nonmissing activity-day values within NHANES. Separately, 756
of 1968 unique age-eligible IDs (38.4%) had at least one matched record
whose activity-day value did not agree with NHANESraw. These are
different audit findings: within-NHANES duplicate conflicts are not
equivalent to cross-dataset mismatches. The cycle-specific comparison
below uses matched ID-cycle records. All 2983 records matched to
NHANESraw; the activity-day disagreement rate was 0% in 2009–2010 and
77% in 2011–2012. The comparison documents discrepancies but does not
identify their upstream cause.

Code

``` r
cycle_display <- audit_cycle
names(cycle_display) <- c("Survey cycle", "Age-eligible records", "Matched records", "Unmatched records", "Disagreeing activity-day records", "Disagreement among matched records")
cycle_display[[6]] <- sprintf("%.1f%%", 100 * cycle_display[[6]])
knitr::kable(cycle_display, row.names = FALSE)
```

| Survey cycle | Age-eligible records | Matched records | Unmatched records | Disagreeing activity-day records | Disagreement among matched records |
|:---|---:|---:|---:|---:|:---|
| 2009_10 | 1546 | 1546 | 0 | 0 | 0.0% |
| 2011_12 | 1437 | 1437 | 0 | 1107 | 77.0% |

Table 3: Matched age-eligible records and activity-day agreement by
survey cycle.

Code

``` r
group_display <- audit_group
names(group_display) <- c("Survey cycle", "Participation", "Records", "Missing activity days", "Disagreeing activity days", "Missing (%)", "Disagreeing (%)")
group_display[[6]] <- sprintf("%.1f%%", 100 * group_display[[6]])
group_display[[7]] <- sprintf("%.1f%%", 100 * group_display[[7]])
knitr::kable(group_display, row.names = FALSE)
```

| Survey cycle | Participation | Records | Missing activity days | Disagreeing activity days | Missing (%) | Disagreeing (%) |
|:---|:---|---:|---:|---:|:---|:---|
| 2009_10 | No | 662 | 662 | 0 | 100.0% | 0.0% |
| 2011_12 | No | 513 | 275 | 238 | 53.6% | 46.4% |
| 2009_10 | Yes | 884 | 0 | 0 | 0.0% | 0.0% |
| 2011_12 | Yes | 924 | 487 | 869 | 52.7% | 94.0% |

Table 4: Activity-day missingness and cross-dataset disagreement by
survey cycle and participation status.

The participation analysis uses both survey cycles because
participation, measured pulse, and demographic covariates were
consistent across the repeated records. The primary frequency analysis
is limited to 2009–2010, where activity-day values agree between the two
teaching datasets. Matched NHANESraw values from both cycles are
retained separately for an explicitly exploratory supplementary
analysis.

### 3.3 Missingness and Analytical Cohorts

In the participation cohort, 98 unique participants had missing measured
pulse and were excluded from the regression sample; BMI was not
required. The frequency cohorts additionally require a valid day count
and complete model variables. Across cycles, 1180 active unique IDs
matched to NHANESraw and 0 did not match. Among matched participants, 0
had missing days, 0 had invalid nonmissing values, and 55 had missing
measured pulse. The final complete-case sample was 1125. Cycle-specific
counts are shown below.

Code

``` r
freq_selection_display <- freq_selection
names(freq_selection_display) <- c("Survey cycle", "Active unique IDs", "Matched to NHANESraw", "Unmatched", "Missing days among matched", "Invalid days among matched", "Valid days", "Missing measured pulse among matched", "Final complete cases")
knitr::kable(freq_selection_display, row.names = FALSE)
```

| Survey cycle | Active unique IDs | Matched to NHANESraw | Unmatched | Missing days among matched | Invalid days among matched | Valid days | Missing measured pulse among matched | Final complete cases |
|:---|---:|---:|---:|---:|---:|---:|---:|---:|
| 2009_10 | 597 | 597 | 0 | 0 | 0 | 597 | 26 | 571 |
| 2011_12 | 583 | 583 | 0 | 0 | 0 | 583 | 29 | 554 |

Table 5: Supplementary frequency sample selection by survey cycle.

## 4 Methodology: Statistical Framework

### 4.1 Regression Models

For the participation analysis, unadjusted and demographically adjusted
ordinary least squares models were fitted on the same 1870 unique-ID
complete cases. No was the reference category for `PhysActive`. The
adjusted coefficient estimates the mean measured-pulse difference
between active and inactive participants conditional on age, sex, and
race/ethnicity.

Among active participants, frequency models regress measured pulse on
reported activity days, with a second model adjusting for age, sex, and
race/ethnicity. The primary analysis uses the 2009–2010 NHANES value;
the supplementary analysis uses matched NHANESraw days, includes survey
cycle as a covariate, and also reports cycle-specific adjusted slopes. A
linear slope represents the mean pulse difference associated with one
additional activity day per week.

### 4.2 Covariate Selection

Age, sex, and race/ethnicity are demographic covariates used to account
for measured differences that may relate to both activity and pulse.
Their inclusion does not guarantee removal of confounding. The sex
interaction model evaluates effect modification by adding the
`PhysActive × Sex` product term. Male and inactive participants are the
reference groups. Female-specific association estimates use a linear
combination of model coefficients and their covariance matrix.

BMI is added only as a sensitivity analysis on a common BMI-complete
sample. Because data are cross-sectional, BMI is not assumed to be a
confirmed confounder or mediator. Resampling sensitivity compares the
unique-ID estimate with the point estimate from all age-eligible
teaching records. The resampled records include repeated IDs, so
ordinary independent-record standard errors, intervals, and P values are
not interpreted for that comparison.

### 4.3 Model Assumptions and Assessment

The linear models assume an approximately linear conditional mean,
independent errors, and variance that is reasonably constant for
conventional standard errors; residual normality mainly informs
small-sample inference. The adjusted participation model was inspected
using residual-versus-fitted, normal Q–Q, scale-location, and Cook’s
distance plots. The plots showed tail departures and some residuals
beyond three standard deviations, but no single observation had a large
Cook’s distance; no records were deleted. No strong funnel pattern was
evident. Activity-frequency models additionally assume a linear
relationship across 1–7 reported days. All results are associational,
not causal.

## 5 Evidence: Physical Activity and Pulse Rate

### 5.1 Participant Characteristics

Table [Table 6](#tbl-nhanes-characteristics) summarizes the unique
eligible participants by activity status. Sex and race/ethnicity
percentages use each full activity-status group as the denominator. BMI
and measured-pulse means use available observations, with valid and
missing counts shown explicitly.

Code

``` r
knitr::kable(table1, row.names = FALSE)
```

| Characteristic | Inactive | Active |
|:---|:---|:---|
| Participants | N = 788 | N = 1180 |
| Age, mean (SD) | 30.1 (6.5) | 29.2 (6.4) |
| Female, n (%) | 446 (56.6%) | 549 (46.5%) |
| Male, n (%) | 342 (43.4%) | 631 (53.5%) |
| Race/ethnicity: Black | 137 (17.4%) | 168 (14.2%) |
| Race/ethnicity: Hispanic | 81 (10.3%) | 88 (7.5%) |
| Race/ethnicity: Mexican | 152 (19.3%) | 132 (11.2%) |
| Race/ethnicity: White | 349 (44.3%) | 660 (55.9%) |
| Race/ethnicity: Other | 69 (8.8%) | 132 (11.2%) |
| BMI, mean (SD); available and missing n | 29.3 (8.0); available n = 782; missing n = 6 | 27.7 (6.5); available n = 1173; missing n = 7 |
| Measured pulse, mean (SD); available and missing n | 76.4 (12.2); available n = 745; missing n = 43 | 73.2 (11.3); available n = 1125; missing n = 55 |

Table 6: Participant characteristics by physical activity status. Sex
and race/ethnicity percentages use each group’s total N;
continuous-variable means use available observations.

The overall measured-pulse distribution and activity-group distributions
are shown below. The boxplot describes the unadjusted difference; the
regression estimates provide the adjusted comparison.

Code

``` r
hist_plot
```

![](nhanes-analysis_files/figure-html/fig-pulse-distribution-1.png)

Figure 1: Distribution of measured pulse rate in the unique-participant
participation sample.

Code

``` r
activity_plot
```

![](nhanes-analysis_files/figure-html/fig-pulse-by-activity-1.png)

Figure 2: Measured pulse by self-reported physical activity
participation.

### 5.2 Physical Activity Participation

In the unadjusted model, active participants had an estimated mean
measured pulse 3.16 bpm lower than inactive participants. After
demographic adjustment, the mean difference was -3.045 bpm (95% CI
\[-4.116, -1.973\]; p-value = 2.86e-08). The adjustment modestly
attenuated the association.

Code

``` r
knitr::kable(regression_display(main_regression), row.names = FALSE, digits = 3)
```

| Model | N participants | Estimate (bpm) | Standard error | P-value | 95% CI |
|:---|---:|---:|---:|:---|:---|
| Unadjusted | 1870 | -3.164 | 0.549 | 9.89e-09 | \[-4.242, -2.087\] |
| Demographically adjusted | 1870 | -3.045 | 0.546 | 2.86e-08 | \[-4.116, -1.973\] |

Table 7: Unadjusted and demographically adjusted participation
regression estimates. Both models use the same unique participants; No
is the reference category.

### 5.3 Weekly Activity Frequency

Among active participants in 2009–2010, each additional reported
activity day per week was associated with 0.627 bpm lower measured pulse
on average (95% CI \[-1.129, -0.125\]; p-value = 0.014). This is an
average fitted linear association, not evidence of a verified linear or
causal dose-response.

Code

``` r
frequency_plot
```

![](nhanes-analysis_files/figure-html/fig-pulse-frequency-1.png)

Figure 3: Unadjusted mean measured pulse by reported activity days per
week among active participants in the 2009–2010 survey cycle. Error bars
show 95% t-based confidence intervals; x-axis labels show group sample
sizes.

The plotted unadjusted group means are not strictly monotonic across
activity days. The higher-frequency groups are smaller, particularly the
6-day group (n = 17), so those means are less precise. The regression
slope summarizes an average linear association and does not establish a
dose-response pattern.

Code

``` r
knitr::kable(regression_display(frequency_results, "Activity days per week", "bpm per additional activity day per week"), row.names = FALSE, digits = 3)
```

| Analysis | N participants | Estimate (bpm per additional activity day per week) | Standard error | P-value | 95% CI |
|:---|---:|---:|---:|:---|:---|
| Primary unadjusted | 571 | -0.640 | 0.261 | 0.014 | \[-1.153, -0.128\] |
| Primary adjusted | 571 | -0.627 | 0.256 | 0.014 | \[-1.129, -0.125\] |
| NHANESraw exploratory adjusted | 1125 | -0.452 | 0.185 | 0.015 | \[-0.815, -0.089\] |
| Cycle-specific 2009_10 | 571 | -0.627 | 0.256 | 0.014 | \[-1.129, -0.125\] |
| Cycle-specific 2011_12 | 554 | -0.310 | 0.270 | 0.251 | \[-0.841, 0.220\] |

Table 8: Primary 2009–2010 and supplementary NHANESraw
activity-frequency regression estimates. The supplementary analysis uses
matched source values and adjusts for survey cycle.

The NHANESraw supplementary estimate is exploratory. The combined
adjusted association was -0.452 bpm per additional day; cycle-specific
estimates are reported in the table. Differences in cycle-specific P
values do not establish that the slopes differ between cycles.

### 5.4 Sex-Specific Associations

The sex interaction model estimated an activity-participation
association of -3.221 bpm in males (95% CI \[-4.760, -1.683\]) and
-2.882 bpm in females (95% CI \[-4.360, -1.404\]). The female-minus-male
interaction coefficient was 0.340 bpm (95% CI \[-1.782, 2.461\]; p-value
= 0.753). There was no statistically significant evidence of effect
modification by sex; this does not demonstrate identical associations.
Both subgroup contrasts were estimated from the full 1,870-participant
interaction model.

Code

``` r
sex_counts_display <- sex_counts
sex_counts_display$Sex <- factor(sex_counts_display$Sex, levels = c("male", "female"), labels = c("Male", "Female"))
sex_counts_display$PhysActive <- factor(sex_counts_display$PhysActive, levels = c("No", "Yes"), labels = c("Inactive", "Active"))
names(sex_counts_display) <- c("Sex", "Physical activity status", "Participants")
knitr::kable(sex_counts_display, row.names = FALSE)
```

| Sex    | Physical activity status | Participants |
|:-------|:-------------------------|-------------:|
| Male   | Inactive                 |          329 |
| Female | Inactive                 |          416 |
| Male   | Active                   |          607 |
| Female | Active                   |          518 |

Table 9: Participants by sex and physical activity status in the
interaction-model sample.

Code

``` r
sex_display <- sex_table
sex_display$`95% CI` <- sprintf("[%.3f, %.3f]", sex_display$conf_low, sex_display$conf_high)
sex_display$`P-value` <- fmt_p(sex_display$p_value)
sex_display <- sex_display[c("Sex", "estimate", "se", "95% CI", "P-value", "Subgroup N")]
names(sex_display) <- c("Sex", "Estimate (bpm)", "Standard error", "95% CI", "P-value", "Subgroup participants (N)")
knitr::kable(sex_display, row.names = FALSE, digits = 3)
```

| Sex | Estimate (bpm) | Standard error | 95% CI | P-value | Subgroup participants (N) |
|:---|---:|---:|:---|:---|---:|
| male | -3.221 | 0.784 | \[-4.760, -1.683\] | 4.18e-05 | 936 |
| female | -2.882 | 0.754 | \[-4.360, -1.404\] | 1.36e-04 | 934 |

Table 10: Sex-specific activity contrasts from the full
1,870-participant interaction model. Estimates are linear combinations
using the fitted covariance matrix.

Code

``` r
interaction_display <- interaction_result
interaction_display$`95% CI` <- sprintf("[%.3f, %.3f]", interaction_display$conf_low, interaction_display$conf_high)
interaction_display$`P-value` <- fmt_p(interaction_display$p_value)
interaction_display <- interaction_display[c("estimate", "se", "95% CI", "P-value", "n")]
names(interaction_display) <- c("Interaction coefficient (bpm)", "Standard error", "95% CI", "P-value", "Full interaction model participants (N)")
knitr::kable(interaction_display, row.names = FALSE, digits = 3)
```

| Interaction coefficient (bpm) | Standard error | 95% CI | P-value | Full interaction model participants (N) |
|---:|---:|:---|:---|---:|
| 0.34 | 1.082 | \[-1.782, 2.461\] | 0.753 | 1870 |

Table 11: Female-minus-male interaction coefficient from the full
participation model.

Code

``` r
sex_plot
```

![](nhanes-analysis_files/figure-html/fig-sex-associations-1.png)

Figure 4: Adjusted activity-participation associations with measured
pulse by sex. Points and 95% confidence intervals are contrasts from the
full interaction model.

### 5.5 Regression Diagnostics

The diagnostic panels assess residual patterns, distributional
departures, scale changes, and influence for the adjusted participation
model. Labeled observation numbers are row indices in the complete-case
sample, not participant IDs. They do not constitute complete
verification of the assumptions for the other models.

Code

``` r
oldpar <- par(mfrow = c(2, 2), mar = c(4, 4, 2, 1), oma = c(0, 0, 0, 0),
              cex = .82, mgp = c(2.1, .65, 0))
plot(m_adj, which = c(1, 2, 3, 4), sub.caption = "", id.n = 3, cex.id = .42,
     col = academic_colors[["indigo"]],
     panel = function(x, y, ...) graphics::panel.smooth(x, y,
       col = academic_colors[["indigo"]], col.smooth = academic_colors[["terracotta"]]),
     cook.col = academic_colors[["gold"]])
par(oldpar)
```

![](nhanes-analysis_files/figure-html/fig-model-diagnostics-1.png)

Figure 5: Diagnostic plots for the demographically adjusted
participation model: residuals versus fitted, normal Q–Q,
scale-location, and Cook’s distance. Labeled observations are
complete-case row indices, not participant IDs.

## 6 Robustness: Sensitivity to Analytical Decisions

### 6.1 Additional BMI Adjustment

BMI was missing for 9 members of the demographic-model sample (1870
participants), leaving 1861 participants for both BMI sensitivity
models. The adjusted activity coefficient changed from -3.034 to -2.624
bpm after adding BMI. This change does not establish a causal role for
BMI.

Code

``` r
knitr::kable(regression_display(bmi_coefficients), row.names = FALSE, digits = 3)
```

| Model | N participants | Estimate (bpm) | Standard error | P-value | 95% CI |
|:---|---:|---:|---:|:---|:---|
| BMI-complete demographic model | 1861 | -3.034 | 0.545 | 2.99e-08 | \[-4.103, -1.965\] |
| BMI-adjusted model | 1861 | -2.624 | 0.535 | 9.98e-07 | \[-3.673, -1.576\] |

Table 12: Participation coefficients from both models fitted to the same
BMI-complete participants.

### 6.2 Influence of Resampling

The adjusted point estimate was -3.045 bpm in the unique-ID sample and
-2.642 bpm when the original resampled records were retained. Direction
was unchanged, but repeated participants violate the ordinary
independent-observation assumption. We therefore provide no ordinary OLS
interval or P value for the resampled-record estimate.

Code

``` r
resampling$Estimate <- sprintf("%.3f", resampling$Estimate)
knitr::kable(resampling, row.names = FALSE, digits = 3)
```

| Model | Records | Unique participant IDs | Estimate |
|:---|---:|---:|:---|
| Unique-ID adjusted model | 1870 | 1870 | -3.045 |
| Original resampled-record adjusted model | 2851 | 1870 | -2.642 |

Table 13: Unique-participant and original resampled-record estimates.
Record and unique-ID counts are shown; no independent-record confidence
interval is reported for the resampled model.

### 6.3 Alternative Activity Frequency Data

The cross-cycle NHANESraw analysis is an exploratory check, not a
replacement for the primary 2009–2010 analysis. Its interpretation is
limited by incomplete source validation and by the observed 2011–2012
discrepancy.

### 6.4 Comparison across Model Specifications

Across the displayed specifications, the estimated association remained
negative, ranging from -3.164 to -2.624 bpm. The estimates are
reasonably consistent in direction, but they do not rule out residual
confounding or selection effects.

Code

``` r
comparison_plot
```

![](nhanes-analysis_files/figure-html/fig-coefficient-comparison-1.png)

Figure 6: Participation coefficients across model specifications. Error
bars show 95% confidence intervals where valid; the resampled-record
point estimate has no independent-record interval. N denotes unique
participants except for the resampled model, where it denotes records.

## 7 Discussion: Interpretation and Limitations

### 7.1 Principal Findings

In this sample, self-reported activity participation and more frequent
activity were associated with lower measured pulse. Demographic
adjustment only modestly changed the participation estimate, and the sex
interaction analysis did not provide evidence that the participation
association differed by sex. Estimates retained the same direction in
BMI and resampling sensitivity analyses.

### 7.2 Scientific Implications

The findings are compatible with prior evidence that regular exercise
can influence resting heart rate ([Reimers et al.
2018](#ref-reimers2018)). They are best viewed as an observational
analysis of associations in an NHANES teaching sample, not as evidence
of a clinical benefit or an estimate for all U.S. young adults.

### 7.3 Study Limitations

The study is cross-sectional and cannot establish temporality or
causality. Physical activity is self-reported and may be misclassified.
The 2011–2012 activity-frequency discrepancy is substantial, but its
upstream cause is unknown. `NHANESraw` is processed teaching data and
has not been verified here against CDC source files. The resampled
teaching records give repeated participants additional representation;
deduplicating to one row per ID changes those implicit record-level
contributions and does not reproduce the original survey weights. The
unique-ID and complete-case sample is not nationally representative, and
conditioning on complete cases may introduce selection bias if inclusion
is related to activity, pulse, or their determinants. Residual
confounding may remain, activity-frequency models assume a linear
association, and repeated records are not independent. Finally, the data
cannot determine whether BMI is a confounder, mediator, or neither.

### 7.4 Future Directions

Further work would require validated source files and survey design
information, a prespecified approach to repeated records, and richer
measures of activity intensity and health status. Such work could test
whether the observed patterns persist under a design-based analysis
without extending the current results beyond their evidence.

## 8 Conclusion: Key Findings and Takeaways

Among adults aged 19–40 in this NHANES teaching sample, physical
activity participation was associated with lower measured pulse after
demographic adjustment. In the 2009–2010 primary frequency analysis,
more reported activity days were also associated with lower measured
pulse on average, although the observed group means were not strictly
monotonic. The observed associations were directionally similar across
the examined sensitivity analyses, but data discrepancies and the
cross-sectional design limit interpretation. These results describe
associations in the analyzed sample and do not establish that physical
activity caused lower pulse.

## AI Use Disclosure

ChatGPT web was used during project development for research planning,
discussion of statistical methods, explanations of R and NHANES data
characteristics, data-quality investigation ideas, interpretation
discussions, and report-structure planning. OpenAI Codex was used for
code implementation, debugging, analysis execution, tests,
visualization, and report integration. In this final audit, Codex was
asked to “correct the empty regional stacked bar chart,” “verify all
interactive heatmap color values against the source proportions,” and
“audit report tables, figures, citations, and website rendering without
changing the approved analyses.” This disclosure records AI assistance;
the student remains responsible for confirming understanding, accuracy,
and course-policy compliance.

## References

American Heart Association. n.d. “Exercise and Physical Activity.”
Accessed December 14, 2026.
<https://www.heart.org/en/healthy-living/exercise-and-physical-activity>.

Pruim, Randall. 2026. *NHANES: Data from the US National Health and
Nutrition Examination Study*.
<https://doi.org/10.32614/CRAN.package.NHANES>.

Reimers, Anne Kerstin, Guido Knapp, and Carl-Detlev Reimers. 2018.
“Effects of Exercise on the Resting Heart Rate: A Systematic Review and
Meta-Analysis of Interventional Studies.” *Journal of Clinical Medicine*
7 (12): 503. <https://doi.org/10.3390/jcm7120503>.
