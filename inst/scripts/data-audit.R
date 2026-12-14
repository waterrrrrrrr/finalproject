# Exploratory input audit; run from the repository root.
# ChatGPT-assisted diagnostic script, 2026-12-14. No inferential results.
if (!requireNamespace("NHANES", quietly = TRUE)) {
  stop("Install NHANES first: install.packages('NHANES')")
}

nh <- NHANES::NHANES
required_nh <- c("ID", "Age", "Sex", "Race1", "PhysActive",
                 "PhysActiveDays", "Pulse", "BMI")
stopifnot(all(required_nh %in% names(nh)))
young <- nh[!is.na(nh$Age) & nh$Age >= 19 & nh$Age <= 40, required_nh]
cat("\nNHANES package version:", as.character(packageVersion("NHANES")), "\n")
cat("All rows:", nrow(nh), "\nYoung-adult rows:", nrow(young), "\n")
cat("Unique nonmissing IDs:", length(unique(young$ID[!is.na(young$ID)])), "\n")
cat("Repeated nonmissing ID rows:", sum(duplicated(young$ID[!is.na(young$ID)])), "\n")
print(colSums(is.na(young)))
print(table(young$PhysActive, useNA = "ifany"))
print(table(young$PhysActive, young$PhysActiveDays, useNA = "ifany"))
print(summary(young$Pulse))
print(summary(young$BMI))

# Load the exact data snapshot tracked by this project, not the latest online file.
e <- new.env()
load("data/gunleg.rda", envir = e)
stopifnot(exists("gunleg", envir = e, inherits = FALSE))
g <- e$gunleg
cat("\nRAND gunleg dimensions:", paste(dim(g), collapse = " x "), "\n")
print(names(g))
fields <- c("State", "Effective.Date.Year", "Effect", "Law.Class")
stopifnot(all(fields %in% names(g)))
print(colSums(is.na(g[fields])))
print(table(g$State, useNA = "ifany"))
print(table(g$Effect, useNA = "ifany"))
print(table(g$Law.Class, useNA = "ifany"))
print(table(g$Effective.Date.Year, useNA = "ifany"))
print(setdiff(unique(as.character(g$State)), state.name))
