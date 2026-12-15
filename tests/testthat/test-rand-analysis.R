testthat::test_that("state-region mapping uses the four requested labels", {
  out <- rand_state_region(c("New York", "North Dakota", "Alabama", "California", "District of Columbia"))
  testthat::expect_identical(as.character(out[1:4]),
                             c("Northeast", "Midwest", "South", "West"))
  testthat::expect_true(is.na(out[5]))
  testthat::expect_identical(levels(out), rand_region_levels())
})

testthat::test_that("preparation retains inclusive year endpoints and codes effects", {
  x <- data.frame(
    Law.ID = paste0("ID", 1:9),
    State = c(rep("California", 8), "District of Columbia"),
    Effective.Date.Year = c(1999, 2000, 2004, 2005, 2009, 2010, 2020, 2024, 2024),
    Effect = c("Restrictive", "Restrictive", "Permissive", "Restrictive", "Permissive",
               "Restrictive", "Permissive", "Restrictive", "Permissive"),
    Law.Class = "example class", stringsAsFactors = FALSE
  )
  out <- rand_prepare_data(x)$data
  testthat::expect_equal(out$EffectiveYear, c(2000L, 2004L, 2005L, 2009L, 2010L, 2020L, 2024L))
  testthat::expect_equal(as.character(out$Period),
    c("2000–2004", "2000–2004", "2005–2009", "2005–2009", "2010–2014", "2020–2024", "2020–2024"))
  testthat::expect_equal(out$Restrictive, c(1L, 0L, 1L, 0L, 1L, 0L, 1L))
  testthat::expect_equal(levels(out$LawClass), "example class")
})

testthat::test_that("group summaries use eligible-entry denominators", {
  x <- data.frame(Effect = factor(c("Restrictive", "Permissive", "Permissive"),
                                  levels = c("Permissive", "Restrictive")),
                  Restrictive = c(1L, 0L, 0L),
                  Region = factor(c("West", "West", "Midwest"), levels = rand_region_levels()))
  out <- rand_entry_summary(x, "Region", complete = TRUE)
  west <- out[out$Region == "West", ]
  midwest <- out[out$Region == "Midwest", ]
  south <- out[out$Region == "South", ]
  testthat::expect_equal(west$total_entries, 2L)
  testthat::expect_equal(west$restrictive_entries, 1L)
  testthat::expect_equal(west$permissive_entries, 1L)
  testthat::expect_equal(west$restrictive_proportion, .5)
  testthat::expect_equal(midwest$restrictive_proportion, 0)
  testthat::expect_equal(south$total_entries, 0L)
  testthat::expect_true(is.na(south$restrictive_proportion))
  testthat::expect_true(is.na(south$permissive_proportion))
})

testthat::test_that("prepared bundled RAND data has the expected analytical scope", {
  utils::data("gunleg", package = "finalproject", envir = environment())
  out <- rand_prepare_data(gunleg)
  testthat::expect_equal(nrow(out$data), 550L)
  testthat::expect_equal(length(unique(out$data$State)), 50L)
  testthat::expect_equal(range(out$data$EffectiveYear), c(2000L, 2024L))
  testthat::expect_false(any(out$data$State == "District of Columbia", na.rm = TRUE))
  testthat::expect_false(any(out$data$EffectiveYear == 2025L))
  testthat::expect_equal(sum(out$data$Restrictive), sum(out$data$Effect == "Restrictive"))
})

testthat::test_that("regression data uses Midwest and the first period as treatment references", {
  x <- data.frame(
    Law.ID = paste0("ID", 1:5),
    State = c("California", "New York", "Texas", "Ohio", "California"),
    Effective.Date.Year = c(2000, 2005, 2010, 2015, 2024),
    Effect = c("Restrictive", "Permissive", "Restrictive", "Permissive", "Restrictive"),
    Law.Class = "example class", stringsAsFactors = FALSE
  )
  d <- rand_prepare_regression_data(rand_prepare_data(x)$data)
  testthat::expect_identical(levels(d$Region)[1], "Midwest")
  testthat::expect_identical(levels(d$Period)[1], "2000–2004")
  testthat::expect_false(is.ordered(d$Period))
  mm <- stats::model.matrix(~ Region + Period, d)
  testthat::expect_true("RegionNortheast" %in% colnames(mm))
  testthat::expect_true("Period2005–2009" %in% colnames(mm))
  testthat::expect_false(any(grepl("\\.(L|Q|C|[0-9]+)$", colnames(mm))))
  testthat::expect_equal(d$YearCentered, c(-12L, -7L, -2L, 3L, 12L))
})

testthat::test_that("association summaries use the restrictive-entry denominator", {
  x <- data.frame(Region = factor(c("Northeast", "Northeast", "West"),
                                  levels = rand_region_levels()),
                  Restrictive = c(1L, 0L, 1L))
  out <- rand_region_association(x)
  testthat::expect_equal(unname(out$counts["Northeast", "Restrictive"]), 1L)
  testthat::expect_equal(out$region_proportions$restrictive_proportion[1], .5)
  testthat::expect_true(is.na(out$region_proportions$restrictive_proportion[2]))
  testthat::expect_equal(sum(out$counts), 3L)
  testthat::expect_true(is.finite(out$cramer_v))
  testthat::expect_equal(nrow(out$pairwise_differences), 6L)
})

testthat::test_that("heatmap data exposes all counts and separates empty from zero-share cells", {
  x <- data.frame(Law.ID = paste0("ID", 1:3),
                  State = c("New York", "New York", "California"),
                  Effective.Date.Year = c(2000, 2001, 2000),
                  Effect = c("Restrictive", "Permissive", "Permissive"),
                  Law.Class = "example class", stringsAsFactors = FALSE)
  d <- rand_prepare_data(x)$data
  heat <- rand_region_period_heatmap_data(d)
  northeast <- heat[heat$Region == "Northeast" & heat$Period == "2000–2004", ]
  west <- heat[heat$Region == "West" & heat$Period == "2000–2004", ]
  south <- heat[heat$Region == "South" & heat$Period == "2000–2004", ]
  testthat::expect_equal(nrow(heat), 20L)
  testthat::expect_equal(northeast$total_entries, 2L)
  testthat::expect_equal(northeast$restrictive_percent, 50)
  testthat::expect_identical(northeast$cell_label, "50%\nN=2*")
  testthat::expect_equal(west$total_entries, 1L)
  testthat::expect_equal(west$restrictive_percent, 0)
  testthat::expect_true(west$small_denominator)
  testthat::expect_identical(west$cell_label, "0%\nN=1*")
  testthat::expect_identical(unname(rand_heatmap_text_colour(c(0, 100))), c("#252525", "#FFFFFF"))
  testthat::expect_true(grepl("Restrictive entries: 0", west$hover_text))
  testthat::expect_true(south$no_records)
  testthat::expect_true(is.na(south$restrictive_percent))
  testthat::expect_identical(south$cell_label, "No records")
  testthat::expect_true(grepl("No eligible legislative entries", south$hover_text))
})

testthat::test_that("regional composition plot uses complete within-region proportions", {
  testthat::skip_if_not_installed("ggplot2")
  utils::data("gunleg", package = "finalproject", envir = environment())
  d <- rand_prepare_regression_data(rand_prepare_data(gunleg)$data)
  composition <- rand_region_effect_data(d)
  testthat::expect_equal(nrow(composition), 8L)
  testthat::expect_true(all(is.finite(composition$share)))
  testthat::expect_equal(as.numeric(tapply(composition$share, composition$Region, sum)), rep(1, 4))
  keys <- paste(as.character(composition$Region), as.character(composition$Effect))
  expected <- c("Northeast Permissive" = 12L, "Northeast Restrictive" = 114L,
                "Midwest Permissive" = 53L, "Midwest Restrictive" = 64L,
                "South Permissive" = 62L, "South Restrictive" = 82L,
                "West Permissive" = 29L, "West Restrictive" = 134L)
  actual <- stats::setNames(composition$N, keys)
  testthat::expect_equal(unname(actual[names(expected)]), unname(expected))

  warnings <- character()
  built <- withCallingHandlers(ggplot2::ggplot_build(rand_region_composition_plot(d)),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  bars <- built$data[[1L]]
  testthat::expect_length(warnings, 0L)
  testthat::expect_equal(nrow(bars), 8L)
  testthat::expect_true(all(is.finite(bars$ymin) & is.finite(bars$ymax)))
  testthat::expect_true(all(bars$ymax > bars$ymin))
  testthat::expect_equal(as.numeric(tapply(bars$ymax - bars$ymin, bars$x, sum)), rep(1, 4))
})

testthat::test_that("regional odds-ratio points and intervals stay keyed to model estimates", {
  testthat::skip_if_not_installed("ggplot2")
  model_colors <- c("M1: Region" = "#3C405B", "M2: Region + year" = "#82B29A",
                    "M3: Region + period" = "#DF7A5E",
                    "M4: Region + period + law class" = "#F2CC8E")
  model_order <- names(model_colors)
  model_data <- expand.grid(
    model_label = model_order,
    Region = c("West", "South", "Northeast"),
    stringsAsFactors = FALSE
  )
  model_data$odds_ratio <- exp(seq(-.3, .8, length.out = 12L))
  model_data$or_ci_low <- model_data$odds_ratio * .72
  model_data$or_ci_high <- model_data$odds_ratio * 1.31
  model_data$Inference <- ifelse(model_data$model_label == model_order[4L],
                                 "Model-based Wald", "State-clustered HC1")
  plot <- rand_model_effect_plot(model_data, model_colors)
  built <- ggplot2::ggplot_build(plot)
  intervals <- built$data[[2L]]
  points <- built$data[[3L]]

  testthat::expect_equal(nrow(points), 12L)
  testthat::expect_equal(nrow(intervals), 12L)
  testthat::expect_equal(length(unique(points$y)), 12L)
  testthat::expect_identical(points$y, intervals$y)

  expected <- plot$data[match(points$y, plot$data$plot_y), , drop = FALSE]
  expected_colours <- unname(model_colors[as.character(expected$model_label)])
  testthat::expect_equal(points$x, log10(expected$odds_ratio))
  testthat::expect_equal(intervals$xmin, log10(expected$or_ci_low))
  testthat::expect_equal(intervals$xmax, log10(expected$or_ci_high))
  testthat::expect_identical(points$colour, expected_colours)
  testthat::expect_identical(intervals$colour, expected_colours)

  is_model4 <- as.character(expected$model_label) == model_order[4L]
  testthat::expect_equal(points$shape, ifelse(is_model4, 17, 16))
  testthat::expect_identical(as.character(intervals$linetype),
                             ifelse(is_model4, "22", "solid"))
})

testthat::test_that("static heatmap separates percentage from secondary cell counts", {
  testthat::skip_if_not_installed("ggplot2")
  utils::data("gunleg", package = "finalproject", envir = environment())
  d <- rand_prepare_regression_data(rand_prepare_data(gunleg)$data)
  warnings <- character()
  plot <- rand_region_period_heatmap_plot(d)
  built <- withCallingHandlers(ggplot2::ggplot_build(plot), warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  testthat::expect_length(warnings, 0L)
  testthat::expect_equal(nrow(built$data[[1L]]), 20L)
  testthat::expect_equal(nrow(built$data[[2L]]), 20L)
  testthat::expect_equal(nrow(built$data[[3L]]), 20L)
  testthat::expect_true("100%" %in% built$data[[2L]]$label)
  testthat::expect_true("N=14*" %in% built$data[[3L]]$label)
  testthat::expect_identical(plot$scales$get_scales("fill")$limits, c(0, 100))
})

testthat::test_that("interactive heatmap serializes actual keyed proportions and tooltips", {
  testthat::skip_if_not_installed("plotly")
  utils::data("gunleg", package = "finalproject", envir = environment())
  d <- rand_prepare_regression_data(rand_prepare_data(gunleg)$data)
  cells <- rand_region_period_heatmap_data(d)
  built <- plotly::plotly_build(rand_plotly_region_period_heatmap(d))
  trace <- built$x$data[[which(vapply(built$x$data, function(x) identical(x$type, "heatmap"), logical(1)))[1L]]]
  regions <- rand_region_levels()
  periods <- levels(d$Period)
  testthat::expect_identical(as.character(trace$x), periods)
  testthat::expect_equal(as.numeric(trace$y), seq_along(regions))
  testthat::expect_equal(trace$zmin, 0)
  testthat::expect_equal(trace$zmax, 1)
  testthat::expect_identical(dim(trace$z), c(4L, 5L))
  for (i in seq_along(regions)) {
    for (j in seq_along(periods)) {
      cell <- cells[as.character(cells$Region) == regions[i] &
                    as.character(cells$Period) == periods[j], , drop = FALSE]
      testthat::expect_equal(as.numeric(trace$z[i, j]), cell$restrictive_proportion)
      testthat::expect_identical(trace$text[i, j], cell$hover_text)
    }
  }
  cell_check <- function(region, period, expected) {
    i <- match(region, regions); j <- match(period, periods)
    actual <- trace$text[i, j]
    testthat::expect_true(all(vapply(expected, grepl, logical(1), x = actual, fixed = TRUE)))
  }
  cell_check("Midwest", "2005–2009", c("Restrictive entries: 8", "Permissive entries: 22",
                                        "Total eligible entries: 30", "Restrictive percentage: 26.7%"))
  cell_check("West", "2015–2019", c("Restrictive entries: 36", "Permissive entries: 7",
                                      "Total eligible entries: 43", "Restrictive percentage: 83.7%"))
  cell_check("Northeast", "2005–2009", c("Restrictive entries: 14", "Permissive entries: 0",
                                           "Total eligible entries: 14", "Restrictive percentage: 100.0%",
                                           "Small denominator (N < 20)"))
  annotations <- built$x$layout$annotations
  testthat::expect_length(annotations, 20L)
  testthat::expect_true(all(vapply(annotations, function(x) identical(x$captureevents, FALSE), logical(1))))
})

testthat::test_that("state weighting gives each eligible state equal weight", {
  x <- data.frame(State = factor(c("A", "A", "B"), levels = c("A", "B", "C")),
                  Region = factor(c("West", "West", "West"), levels = rand_region_levels()),
                  Restrictive = c(1L, 1L, 0L))
  out <- rand_weighted_region_summary(x)
  west <- out[out$Region == "West", ]
  south <- out[out$Region == "South", ]
  testthat::expect_equal(west$eligible_states, 2L)
  testthat::expect_equal(west$total_entries, 3L)
  testthat::expect_equal(west$entry_weighted_proportion, 2/3)
  testthat::expect_equal(west$state_weighted_proportion, .5)
  testthat::expect_equal(west$difference_pp, 100 * (.5 - 2/3))
  testthat::expect_equal(c(west$state_minimum, west$state_median, west$state_maximum), c(0, .5, 1))
  testthat::expect_equal(south$eligible_states, 0L)
  testthat::expect_equal(south$total_entries, 0L)
  testthat::expect_true(is.na(south$entry_weighted_proportion))
  testthat::expect_true(is.na(south$state_weighted_proportion))
})

testthat::test_that("leave-one-state-out differences are signed and handle empty remainders", {
  x <- data.frame(State = factor(c("A", "A", "B", "C"), levels = c("A", "B", "C")),
                  Region = factor(c("West", "West", "West", "Northeast"), levels = rand_region_levels()),
                  Restrictive = c(1L, 1L, 0L, 1L))
  out <- rand_leave_one_state_out(x)
  state_a <- out[out$State == "A", ]
  state_b <- out[out$State == "B", ]
  state_c <- out[out$State == "C", ]
  testthat::expect_equal(state_a$excluded_entries, 2L)
  testthat::expect_equal(state_a$change_pp, -100 * (2/3))
  testthat::expect_equal(state_b$leave_one_out_proportion, 1)
  testthat::expect_equal(state_b$change_pp, 100 * (1 - 2/3))
  testthat::expect_equal(state_c$remaining_entries, 0L)
  testthat::expect_true(is.na(state_c$leave_one_out_proportion))
  testthat::expect_true(is.na(state_c$change_pp))
  summary <- rand_leave_one_state_summary(x, out)
  west <- summary[summary$Region == "West", ]
  testthat::expect_equal(west$loo_minimum, 0)
  testthat::expect_equal(west$loo_maximum, 1)
  testthat::expect_true(west$most_influential_state %in% c("A", "B"))
})
