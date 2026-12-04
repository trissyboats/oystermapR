# Fixes added to 1.7.1 (Dec 2026), shared with seafloormapRcore 0.1.0.

test_that("assess_gear_feasibility treats positive depth as subtidal", {
  df <- data.frame(lat = 56.4, lon = -5.5,
                   depth = c(10, -1),                # subtidal, intertidal
                   current_velocity = 0.2,
                   substrate_hardness_class = "hard")
  out <- suppressMessages(assess_gear_feasibility(df, verbose = FALSE))
  # Longline needs 4-25 m: the 10 m point fits, the -1 m point does not
  expect_equal(out$gear_longline_feasible, c(TRUE, FALSE))
  # Intertidal rack needs -2 to 2 m: the reverse
  expect_equal(out$gear_intertidal_rack_feasible, c(FALSE, TRUE))
})

test_that("sensitivity_analysis holds categorical variables at their most common class", {
  s   <- read.csv(system.file("extdata", "sample_survey.csv",
                              package = "oystermapR"))
  res <- suppressMessages(predict_oyster(s, "ostrea_edulis"))
  # The old code coerced categorical columns with as.numeric(), which warned
  # "NAs introduced by coercion" and then scored them as "unknown" (0.5).
  expect_no_warning(
    pd <- suppressMessages(sensitivity_analysis(res, "ostrea_edulis",
                                                "temperature", verbose = FALSE)))
  # Same curve as an explicit background holding the most common classes
  mode_of <- function(x) names(which.max(table(x[!is.na(x) & nzchar(x)])))
  bg <- list(sediment_type       = mode_of(res$sediment_type),
             benthic_communities = mode_of(res$benthic_communities),
             biotope             = mode_of(res$biotope))
  tol <- get_species_tolerances("ostrea_edulis")
  for (v in setdiff(names(tol$scored), c("temperature", names(bg)))) {
    if (v %in% names(res)) bg[[v]] <- median(as.numeric(res[[v]]), na.rm = TRUE)
  }
  pd_bg <- suppressMessages(sensitivity_analysis(res, "ostrea_edulis",
                                                 "temperature", background = bg,
                                                 verbose = FALSE))
  expect_equal(pd$suitability, pd_bg$suitability)
})
