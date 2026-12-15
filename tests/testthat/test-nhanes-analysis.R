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

testthat::test_that("frequency figure retains seven means, intervals, and group sample sizes", {
  testthat::skip_if_not_installed("ggplot2")
  d <- nhanes_prepare_participation(NHANES::NHANES)$unique_id
  d <- d[d$SurveyYr == "2009_10" & d$PhysActive == "Yes" &
           !is.na(d$PhysActiveDays) & d$PhysActiveDays %in% 1:7 &
           d$PhysActiveDays == floor(d$PhysActiveDays), , drop = FALSE]
  d <- d[complete.cases(d[c("Pulse", "PhysActiveDays", "Age", "Sex", "Race1")]), , drop = FALSE]
  summary <- nhanes_frequency_summary(d)
  testthat::expect_equal(summary$days, 1:7)
  testthat::expect_equal(summary$n, c(92L, 113L, 153L, 74L, 75L, 17L, 47L))
  testthat::expect_equal(sum(summary$n), 571L)
  testthat::expect_true(all(is.finite(summary$mean_pulse)))
  testthat::expect_true(all(is.finite(summary$conf_low) & is.finite(summary$conf_high)))
  testthat::expect_true(all(summary$conf_low <= summary$mean_pulse &
                              summary$mean_pulse <= summary$conf_high))
  plot <- nhanes_plot_frequency(summary)
  built <- ggplot2::ggplot_build(plot)
  testthat::expect_equal(nrow(built$data[[1L]]), 7L)
  testthat::expect_equal(nrow(built$data[[2L]]), 7L)
  testthat::expect_equal(nrow(built$data[[3L]]), 7L)
  x_labels <- plot$scales$get_scales("x")$get_labels(1:7)
  testthat::expect_true(all(vapply(summary$n, function(n) any(grepl(paste0("n=", n, ")"), x_labels, fixed = TRUE)), logical(1))))
})

testthat::test_that("participation histogram bin counts cover the complete-case sample", {
  testthat::skip_if_not_installed("ggplot2")
  d <- nhanes_prepare_participation(NHANES::NHANES)$unique_id
  d <- d[complete.cases(d[c("Pulse", "PhysActive", "Age", "Sex", "Race1")]), , drop = FALSE]
  plot <- nhanes_plot_participation(d)
  built <- ggplot2::ggplot_build(plot)
  testthat::expect_equal(sum(built$data[[1L]]$count), nrow(d))
  testthat::expect_equal(nrow(d), 1870L)
})
