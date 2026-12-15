testthat::skip_if_not_installed("NHANES")

testthat::test_that("ID consistency treats NA as a value", {
  x <- data.frame(ID = c(1, 1, 2, 2), value = c(1, 1, NA, 2))
  out <- nhanes_id_consistency(x, "value")
  testthat::expect_equal(out$inconsistent, 1)
  testthat::expect_equal(attr(out, "conflicts")$value, "2")
})

testthat::test_that("participation preparation checks before deduplicating", {
  x <- data.frame(
    ID = c(1, 1), Age = c(25, 25), Sex = c("female", "female"),
    Race1 = c("White", "White"), SurveyYr = c("2009_10", "2009_10"),
    PhysActive = c("Yes", "Yes"), Pulse = c(70, 70), BMI = c(25, 25),
    PhysActiveDays = c(3, 5)
  )
  out <- nhanes_prepare_participation(x)
  testthat::expect_equal(nrow(out$age_filtered), 2)
  testthat::expect_equal(nrow(out$unique_id), 1)
  testthat::expect_equal(nrow(out$pulse_complete), 1)
})

testthat::test_that("inconsistent participation variables stop preparation", {
  x <- data.frame(
    ID = c(1, 1), Age = c(25, 25), Sex = c("female", "male"),
    Race1 = c("White", "White"), SurveyYr = c("2009_10", "2009_10"),
    PhysActive = c("Yes", "Yes"), Pulse = c(70, 70), BMI = c(25, 25)
  )
  testthat::expect_error(nhanes_prepare_participation(x), "inconsistent")
})

testthat::test_that("real NHANES preparation has expected Phase 1A sizes", {
  out <- nhanes_prepare_participation(NHANES::NHANES)
  testthat::expect_equal(nrow(out$age_filtered), 2983)
  testthat::expect_equal(nrow(out$unique_id), 1968)
  testthat::expect_equal(nrow(out$pulse_complete), 1870)
  testthat::expect_equal(sum(out$consistency$inconsistent), 0)
})

testthat::test_that("Phase 1C frequency samples use valid days and source agreement", {
  nh <- NHANES::NHANES
  raw <- NHANES::NHANESraw
  prepared <- nhanes_prepare_participation(nh)
  d <- prepared$unique_id
  valid <- !is.na(d$PhysActiveDays) & d$PhysActiveDays %in% 1:7 &
    d$PhysActiveDays == floor(d$PhysActiveDays)
  d <- d[d$SurveyYr == "2009_10" & d$PhysActive == "Yes" & valid, , drop = FALSE]
  d <- d[complete.cases(d[c("Pulse", "PhysActiveDays", "Age", "Sex", "Race1")]), , drop = FALSE]
  ri <- match(paste(d$ID, d$SurveyYr), paste(raw$ID, raw$SurveyYr))
  testthat::expect_equal(nrow(d), 571)
  testthat::expect_false(anyNA(ri))
  testthat::expect_true(all(d$PhysActiveDays == raw$PhysActiveDays[ri]))
})

testthat::test_that("Phase 1C sex interaction sample and BMI complete cases are stable", {
  d <- nhanes_prepare_participation(NHANES::NHANES)$unique_id
  d <- d[complete.cases(d[c("Pulse", "PhysActive", "Age", "Sex", "Race1")]), , drop = FALSE]
  testthat::expect_equal(nrow(d), 1870)
  testthat::expect_equal(sum(is.na(d$BMI)), 9)
  testthat::expect_equal(sum(table(d$Sex, d$PhysActive)), 1870)
})
