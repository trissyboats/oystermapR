library(testthat)

# =============================================================================
# Tolerance-profile validator and .score_numeric() regression tests (1.6.1)
# Every optimal_range / seasonal profile must be scorable as written: full score
# at the optimum, zero points outside it, and no parameter the scorer ignores.
# =============================================================================

`%||%` <- rlang::`%||%`

.read_params <-c("type", "rank", "unit", "note", "optimal_min", "optimal_max",
                  "poor_min", "poor_max", "acceptable_min", "acceptable_max",
                  "absolute_max", "hard_max", "tidal_max", "min_for_food",
                  "data_quality", "temp_threshold")  # temp_threshold: read by .score_row()

.numeric_profiles <- function() {
  out <- list()
  for (sp in list_species()) {
    tol <- get_species_tolerances(sp)
    for (v in names(tol$scored)) {
      p <- tol$scored[[v]]
      if (p$type %in% c("optimal_range", "seasonal") && !is.null(p$optimal_min))
        out[[paste(sp, v)]] <- p
    }
    for (v in names(tol$seasonal_overrides)) {
      for (s in names(tol$seasonal_overrides[[v]])) {
        p <- tol$seasonal_overrides[[v]][[s]]
        if (!is.null(p$optimal_min))
          out[[paste(sp, v, s)]] <- c(list(type = "seasonal"), p)
      }
    }
  }
  out
}

test_that("every numeric profile scores 1 at its optimum and is scorable as written", {
  profs <- .numeric_profiles()
  expect_gt(length(profs), 100)
  for (nm in names(profs)) {
    p   <- profs[[nm]]
    mid <- (p$optimal_min + p$optimal_max) / 2
    expect_equal(oystermapR:::.score_numeric(mid, p), 1, info = nm)

    unknown <- setdiff(names(p), .read_params)
    expect_length(unknown, 0)

    hi <- p$hard_max %||% p$absolute_max %||% p$acceptable_max
    if (!is.null(hi)) {
      expect_gte(hi, p$optimal_max)
      expect_equal(oystermapR:::.score_numeric(hi + 1e-6, p), 0, info = nm)
      if (hi > p$optimal_max)
        expect_gt(oystermapR:::.score_numeric(p$optimal_max + 0.999 * (hi - p$optimal_max), p), 0)
    }
    lo <- p$poor_min %||% p$acceptable_min
    if (!is.null(lo)) expect_lte(lo, p$optimal_min)
  }
})

test_that("substrate_hardness scores 1 across the optimum and falls for soft ground", {
  for (sp in list_species()) {
    tol <- get_species_tolerances(sp)$scored$substrate_hardness
    expect_equal(oystermapR:::.score_numeric(tol$optimal_max, tol), 1, info = sp)
    expect_equal(oystermapR:::.score_numeric(tol$optimal_min, tol), 1, info = sp)
    expect_equal(oystermapR:::.score_numeric(tol$poor_max, tol), 0.5, info = sp)
    expect_equal(oystermapR:::.score_numeric(0, tol), 0, info = sp)
  }
  tol <- get_species_tolerances("ostrea_edulis")$scored$substrate_hardness
  expect_equal(unname(sapply(c(.2, .5, .8, 1), oystermapR:::.score_numeric, params = tol)),
               c(0.4, 1, 1, 1))
})

test_that("current_velocity honours hard_max, tidal_max and min_for_food", {
  cv <- get_species_tolerances("ostrea_edulis")$scored$current_velocity
  expect_gt(oystermapR:::.score_numeric(0.55, cv), 0)
  expect_equal(oystermapR:::.score_numeric(0.45, cv), 0.5)
  expect_equal(oystermapR:::.score_numeric(0.8, cv), 0)
  expect_equal(oystermapR:::.score_numeric(0, cv), 0)
  expect_equal(oystermapR:::.score_numeric(0.05, cv), 0.5)
  expect_equal(oystermapR:::.score_numeric(0.10, cv), 1)
})

test_that("depth hard_max is honoured", {
  d <- get_species_tolerances("ostrea_angasi")$scored$depth
  expect_gt(oystermapR:::.score_numeric(d$hard_max - 1, d), 0)
})
