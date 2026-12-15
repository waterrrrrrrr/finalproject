# Phase 1A: NHANES cleaning, duplicate-ID investigation, and descriptives.
# No regression models and no PhysActiveDays frequency plot are run here.

root <- if (file.exists("DESCRIPTION")) "." else file.path("..", "..")
source(file.path(root, "R", "nhanes-analysis.R"))

out_dir <- file.path(root, "results", "phase1a")
fig_dir <- file.path(out_dir, "figures")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

nh <- NHANES::NHANES
raw <- NHANES::NHANESraw
prepared <- nhanes_prepare_participation(nh)
conflicts <- nhanes_physactive_days_conflicts(nh, raw)
age_filtered <- prepared$age_filtered
unique_id <- prepared$unique_id
pulse_complete <- prepared$pulse_complete

write.csv(nhanes_missingness(nh), file.path(out_dir, "missingness_nhanes_full.csv"), row.names = FALSE)
write.csv(nhanes_missingness(unique_id, c("ID", nhanes_required_participation_vars())),
          file.path(out_dir, "missingness_unique_id.csv"), row.names = FALSE)
write.csv(nhanes_numeric_summary(pulse_complete), file.path(out_dir, "pulse_overall.csv"), row.names = FALSE)
write.csv(nhanes_grouped_numeric_summary(unique_id), file.path(out_dir, "numeric_by_physactive.csv"), row.names = FALSE)
write.csv(nhanes_grouped_counts(unique_id), file.path(out_dir, "categorical_by_physactive.csv"), row.names = FALSE)
write.csv(nhanes_days_missing_by_group(age_filtered), file.path(out_dir, "physactivedays_missing_by_survey_activity.csv"), row.names = FALSE)
write.csv(conflicts$summary, file.path(out_dir, "physactivedays_conflicts.csv"), row.names = FALSE)

ggplot2::ggsave(file.path(fig_dir, "pulse-overall-histogram.png"),
                nhanes_plot_participation(pulse_complete), width = 7, height = 5, dpi = 160)
ggplot2::ggsave(file.path(fig_dir, "pulse-by-physical-activity.png"),
                nhanes_plot_pulse_by_activity(pulse_complete), width = 7, height = 5, dpi = 160)
ggplot2::ggsave(file.path(fig_dir, "physical-activity-by-sex.png"),
                nhanes_plot_activity_by_sex(unique_id), width = 7, height = 5, dpi = 160)
ggplot2::ggsave(file.path(fig_dir, "study-variable-missingness.png"),
                nhanes_plot_missingness(unique_id), width = 7, height = 5, dpi = 160)

same_value <- function(a, b) {
  aa <- as.character(a); bb <- as.character(b)
  (is.na(aa) & is.na(bb)) | (!is.na(aa) & !is.na(bb) & aa == bb)
}
raw_index <- match(nh$ID, raw$ID)
match_table <- data.frame(
  variable = c("SurveyYr", "Age", "Sex", "Race1", "PhysActive", "PhysActiveDays", "Pulse", "BMI"),
  matching_rows = vapply(c("SurveyYr", "Age", "Sex", "Race1", "PhysActive", "PhysActiveDays", "Pulse", "BMI"), function(v) {
    sum(same_value(nh[[v]], raw[[v]][raw_index]))
  }, integer(1)),
  total_rows = nrow(nh)
)

capture.output({
  cat("Phase 1A NHANES audit and descriptive analysis\n")
  cat("Generated:", format(Sys.time()), "\n\n")
  cat("The analysis uses NHANES as supplied. NHANESraw is used only for provenance checks.\n")
  cat("No regression modeling, PhysActiveDays frequency plot, or RAND analysis is included.\n\n")

  cat("=== DIMENSIONS AND TYPES ===\n")
  cat("NHANES:", paste(dim(nh), collapse = " x "), "\n")
  cat("NHANESraw:", paste(dim(raw), collapse = " x "), "\n")
  print(data.frame(variable = c("ID", "Age", "Sex", "Race1", "SurveyYr", "PhysActive", "PhysActiveDays", "Pulse", "BMI"),
                   class = vapply(c("ID", "Age", "Sex", "Race1", "SurveyYr", "PhysActive", "PhysActiveDays", "Pulse", "BMI"),
                                   function(v) paste(class(nh[[v]]), collapse = "/"), character(1))))

  cat("\n=== DUPLICATE ID INVESTIGATION ===\n")
  cat("NHANESraw ID unique:", !anyDuplicated(raw$ID), "\n")
  cat("NHANES rows:", nrow(nh), "; duplicated rows:", sum(duplicated(nh$ID)),
      "; duplicated IDs:", length(unique(nh$ID[duplicated(nh$ID)])), "\n")
  cat("Age 19-40 duplicated IDs:", nrow(conflicts$summary), "\n")
  print(table(conflicts$summary$category))
  cat("\nCategory by SurveyYr:\n")
  print(table(conflicts$summary$category, conflicts$summary$SurveyYr))
  cat("\nCategory by PhysActive:\n")
  print(table(conflicts$summary$category, conflicts$summary$PhysActive))
  cat("\nNHANES versus NHANESraw matching rows:\n")
  print(match_table, row.names = FALSE)
  cat("\nInterpretation: all selected variables match NHANESraw exactly except PhysActiveDays.\n")
  cat("PhysActiveDays mismatches by SurveyYr:\n")
  print(table(nh$SurveyYr, same_value(nh$PhysActiveDays, raw$PhysActiveDays[raw_index])))

  cat("\n=== TEN REPRESENTATIVE CONFLICT IDS ===\n")
  chosen <- c(head(sort(conflicts$summary$ID[conflicts$summary$category == "NA_and_one_valid"]), 5),
              head(sort(conflicts$summary$ID[conflicts$summary$category == "multiple_valid"]), 5))
  for (id in chosen) {
    cat("\nID", id, "category", conflicts$summary$category[match(id, conflicts$summary$ID)], "\n")
    print(age_filtered[age_filtered$ID == as.numeric(id), c("ID", "SurveyYr", "Age", "Sex", "Race1", "PhysActive", "PhysActiveDays", "Pulse", "BMI")], row.names = FALSE)
    ri <- match(as.numeric(id), raw$ID)
    cat("NHANESraw matched record:\n")
    print(raw[ri, c("ID", "SurveyYr", "Age", "Sex", "Race1", "PhysActive", "PhysActiveDays", "Pulse", "BMI")], row.names = FALSE)
  }

  cat("\n=== PARTICIPATION CLEANING STEPS ===\n")
  cat("NHANES full rows:", nrow(nh), "\n")
  cat("Age 19-40 rows:", nrow(age_filtered), "\n")
  cat("Unique ID rows after consistency check:", nrow(unique_id), "\n")
  cat("Pulse-complete unique ID rows:", nrow(pulse_complete), "\n")
  cat("BMI missing rows retained in unique ID dataset:", sum(is.na(unique_id$BMI)), "\n")
  cat("PhysActiveDays missing/conflicting rows were not used for exclusion.\n")

  cat("\n=== DESCRIPTIVE STATISTICS ===\n")
  cat("Pulse summary among Pulse-complete unique IDs:\n")
  print(nhanes_numeric_summary(pulse_complete, "Pulse"), row.names = FALSE)
  cat("\nNumeric summaries by PhysActive:\n")
  print(nhanes_grouped_numeric_summary(unique_id), row.names = FALSE)
  cat("\nSex and Race1 counts by PhysActive:\n")
  print(nhanes_grouped_counts(unique_id), row.names = FALSE)
  cat("\nPhysActiveDays missingness by SurveyYr and PhysActive (age-filtered resampled rows; no deduplication):\n")
  print(nhanes_days_missing_by_group(age_filtered), row.names = FALSE)
  cat("\nMissingness in unique-ID analysis variables:\n")
  print(nhanes_missingness(unique_id, c("ID", nhanes_required_participation_vars())), row.names = FALSE)
}, file = file.path(out_dir, "phase1a-report.txt"))

cat("Wrote Phase 1A outputs to", normalizePath(out_dir), "\n")
