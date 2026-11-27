# Tidal correction: sign, astronomical arguments, timezones, custom stations

# -- Independent reference predictor -------------------------------------------
# Written from the textbook Doodson/Schureman definitions without using any
# package internals. Astronomical mean longitudes are Schureman's polynomials
# (Julian centuries from 1899-12-31 12:00), evaluated at each prediction time,
# not propagated from an epoch with constituent speeds as the package does.
.ref_predict <- function(times, Z0, amp, phase) {
  secs <- as.numeric(times)
  cent <- (secs - as.numeric(as.POSIXct("1899-12-31 12:00:00", tz = "UTC"))) /
    (86400 * 36525)

  s <- 270.437422 + 481267.892000 * cent + 0.002525 * cent^2  # Moon
  h <- 279.696678 +  36000.768925 * cent + 0.000303 * cent^2  # Sun
  p <- 334.328019 +   4069.032206 * cent - 0.010344 * cent^2  # lunar perigee
  N <- 259.182533 -   1934.142397 * cent + 0.002106 * cent^2  # lunar node

  # hour angle of the mean Sun: 180 degrees at 00:00 UT, 15 degrees per hour
  hour_angle <- 180 + 15 * (secs %% 86400) / 3600

  V <- list(
    M2 = 2 * hour_angle + 2 * h - 2 * s,
    S2 = 2 * hour_angle,
    N2 = 2 * hour_angle + 2 * h - 3 * s + p,
    K1 = hour_angle + h - 90,
    O1 = hour_angle + h - 2 * s + 90
  )

  rad <- pi / 180
  n1  <- N * rad
  f_m <- 1 - 0.03731 * cos(n1)
  u_m <- -2.14 * sin(n1)
  f <- list(M2 = f_m, S2 = 1, N2 = f_m,
            K1 = 1.0060 + 0.1150 * cos(n1) - 0.0088 * cos(2 * n1),
            O1 = 1.0089 + 0.1871 * cos(n1) - 0.0147 * cos(2 * n1))
  u <- list(M2 = u_m, S2 = 0, N2 = u_m,
            K1 = -8.86 * sin(n1) + 0.68 * sin(2 * n1),
            O1 = 10.80 * sin(n1) - 1.34 * sin(2 * n1))

  height <- rep(Z0, length(secs))
  for (k in names(amp)) {
    height <- height + f[[k]] * amp[[k]] * cos((V[[k]] + u[[k]] - phase[[k]]) * rad)
  }
  height
}

.test_station <- function() {
  list(
    name = "Test station", lat = 22.0, lon = 39.0, Z0 = 2.0,
    constituents = data.frame(
      name      = c("M2", "S2", "N2", "K1", "O1"),
      amplitude = c(1.20, 0.40, 0.23, 0.11, 0.08),
      phase     = c(100, 135, 80, 200, 160)
    )
  )
}

.times_df <- function(times, depth = 10) {
  data.frame(lat = 56.41, lon = -5.48, depth = depth, date = times,
             stringsAsFactors = FALSE)
}

.heights <- function(df, ...) {
  suppressWarnings(
    auto_tidal_correct(df, verbose = FALSE, ...)
  )$tidal_height_pred_m
}

# -- Sign ----------------------------------------------------------------------

test_that("a 5 m reading at tide +2 m above CD corrects to 3 m", {
  out <- correct_to_chart_datum(data.frame(depth = 5), tidal_height_m = 2,
                                verbose = FALSE)
  expect_equal(out$depth, 3)
})

test_that("scalar and vector tidal heights work and a wrong length errors", {
  df <- data.frame(depth = c(5, 8, 12))
  expect_equal(correct_to_chart_datum(df, 2, verbose = FALSE)$depth, c(3, 6, 10))
  expect_equal(correct_to_chart_datum(df, c(1, 2, 3), verbose = FALSE)$depth,
               c(4, 6, 9))
  expect_error(correct_to_chart_datum(df, c(1, 2), verbose = FALSE),
               "same length")
})

test_that("depth_raw_m is preserved, and dropped with keep_raw = FALSE", {
  df <- data.frame(depth = c(5, 8))
  expect_equal(correct_to_chart_datum(df, 2, verbose = FALSE)$depth_raw_m,
               c(5, 8))
  expect_false("depth_raw_m" %in%
    names(correct_to_chart_datum(df, 2, keep_raw = FALSE, verbose = FALSE)))
})

test_that("drying points are set to 0 with a Chart Datum warning", {
  expect_warning(
    out <- correct_to_chart_datum(data.frame(depth = 1), 2, verbose = FALSE),
    "above Chart Datum"
  )
  expect_equal(out$depth, 0)
})

# -- Astronomical arguments ----------------------------------------------------

test_that("nodal factors on 2026-11-05 are correct", {
  when <- as.POSIXct("2026-11-05 00:00:00", tz = "UTC")
  nf <- oystermapR:::.nodal_factors(when)
  expect_lt(abs(nf$f[["K1"]] - 1.098), 0.005)
  expect_lt(abs(nf$f[["O1"]] - 1.158), 0.005)
  # u_M2 = -2.14 sin(N) and f_M2 = 1 - 0.03731 cos(N) together fix N
  N <- atan2(-nf$u[["M2"]] / 2.14, (1 - nf$f[["M2"]]) / 0.03731) * 180 / pi
  expect_lt(abs(N %% 360 - 326), 0.5)
})

test_that("V0(O1) at the reference epoch is 356.14 degrees", {
  expect_lt(abs(oystermapR:::.V0_J1900[["O1"]] - 356.14), 0.005)
  expect_lt(abs((280.1895 - 2 * 277.0248 - 90) %% 360 - 356.14), 0.005)
})

test_that("predictor agrees with an independent reference to < 1 mm over 30 days", {
  st <- .test_station()
  amp   <- stats::setNames(as.list(st$constituents$amplitude), st$constituents$name)
  phase <- stats::setNames(as.list(st$constituents$phase), st$constituents$name)

  for (start in c("2024-06-01", "2026-11-05", "2031-02-10")) {
    times <- seq(as.POSIXct(start, tz = "UTC"), by = "hour", length.out = 720)
    pkg <- oystermapR:::.predict_harmonic_heights(
      times, oystermapR:::.validate_port_override(st))
    ref <- .ref_predict(times, st$Z0, amp, phase)
    expect_lt(max(abs(pkg - ref)), 0.001)
  }
})

test_that("a row's height does not depend on the other rows supplied", {
  times <- as.POSIXct(c("2020-03-01 06:00", "2023-03-01 06:00",
                        "2031-03-01 06:00"), tz = "UTC")
  alone <- vapply(seq_along(times), function(i) .heights(.times_df(times[i])),
                  numeric(1))
  expect_equal(.heights(.times_df(times)), alone)
})

test_that("one NA timestamp in the middle does not blank the other predictions", {
  times <- as.POSIXct(c("2024-06-15 08:00", NA, "2024-06-15 12:00"), tz = "UTC")
  h <- .heights(.times_df(times))
  expect_equal(is.na(h), c(FALSE, TRUE, FALSE))
})

# -- Timezones and timestamp formats -------------------------------------------

test_that("tz shifts a wall-clock string by the zone's UTC offset", {
  st <- .test_station()
  clock  <- paste("2024-06-15", c("03:30:00", "10:30:00", "16:30:00"))
  summer <- .times_df(clock)
  london <- .heights(summer, tz = "Europe/London", port_override = st)
  utc    <- .heights(summer, tz = "UTC", port_override = st)
  # BST is UTC+1, so each London wall-clock time is one hour earlier in UTC
  earlier <- paste("2024-06-15", c("02:30:00", "09:30:00", "15:30:00"))
  expect_equal(london, .heights(.times_df(earlier), port_override = st))
  expect_gt(max(abs(london - utc)), 0.05)

  winter <- .times_df("2024-01-15 10:30:00")
  expect_equal(.heights(winter, tz = "Europe/London", port_override = st),
               .heights(winter, port_override = st))
})

test_that("an invalid tz errors", {
  expect_error(.heights(.times_df("2024-06-15 10:30"), tz = "Mars/Olympus"),
               "timezone")
})

test_that("ISO 8601, offsets and POSIXct all keep the time of day", {
  at <- function(x, ...) {
    as.numeric(oystermapR:::.parse_survey_time(x, ...)$time)
  }
  want <- as.numeric(as.POSIXct("2024-06-15 10:30:00", tz = "UTC"))
  expect_equal(at("2024-06-15T10:30:00"), want)
  expect_equal(at("2024-06-15T10:30:00Z", tz = "Asia/Riyadh"), want)
  expect_equal(at("2024-06-15 13:30:00+03:00", tz = "Europe/London"), want)
  expect_equal(at("2024-06-15 07:00-0330"), want)
  expect_equal(at("2024/06/15 10:30"), want)
  expect_equal(at(as.POSIXct(want, origin = "1970-01-01", tz = "UTC"),
                  tz = "Asia/Riyadh"), want)
})

test_that("date-only values mean noon in tz and do not disturb other rows", {
  out <- oystermapR:::.parse_survey_time(
    c("2024-06-15", "2024-06-15 10:30:00"), tz = "UTC")
  expect_equal(format(out$time, "%H:%M", tz = "UTC"), c("12:00", "10:30"))
  expect_equal(out$date_only, c(TRUE, FALSE))
  d <- oystermapR:::.parse_survey_time(as.Date("2024-06-15"), tz = "Asia/Riyadh")
  expect_equal(format(d$time, "%H:%M", tz = "UTC"), "09:00")
})

test_that("day-first and junk timestamps are not guessed", {
  out <- oystermapR:::.parse_survey_time(c("15/06/2024 10:30", "junk",
                                           "2024-13-45 10:00", ""))
  expect_true(all(is.na(out$time)))
  expect_error(.heights(.times_df("junk")), "Could not parse")
})

# -- User-supplied station -----------------------------------------------------

test_that("port_override constants are used, anywhere in the world", {
  st <- .test_station()
  times <- as.POSIXct(c("2026-11-05 06:00", "2026-11-05 12:00"), tz = "UTC")
  df <- data.frame(lat = 22.0, lon = 39.0, depth = 10, date = times)
  out <- auto_tidal_correct(df, port_override = st, verbose = FALSE)

  amp   <- stats::setNames(as.list(st$constituents$amplitude), st$constituents$name)
  phase <- stats::setNames(as.list(st$constituents$phase), st$constituents$name)
  expect_equal(out$tidal_height_pred_m,
               .ref_predict(times, st$Z0, amp, phase), tolerance = 1e-3)
  expect_equal(out$depth, 10 - out$tidal_height_pred_m, tolerance = 1e-3)

  # no port search: works without lat/lon and ignores max_port_dist_km
  bare <- df[, c("depth", "date")]
  expect_equal(.heights(bare, port_override = st, max_port_dist_km = 0),
               out$tidal_height_pred_m)
  expect_message(auto_tidal_correct(df, port_override = st), "Test station")
})

test_that("port_override may supply a subset of constituents", {
  st <- .test_station()
  st$constituents <- st$constituents[st$constituents$name == "K1", ]
  expect_true(is.finite(.heights(.times_df("2026-11-05 06:00"),
                                 port_override = st)))
})

test_that("malformed port_override errors clearly", {
  df <- .times_df("2026-11-05 06:00")
  bad <- function(change, pattern) {
    st <- change(.test_station())
    expect_error(.heights(df, port_override = st), pattern)
  }
  expect_error(.heights(df, port_override = "Jeddah"), "must be a list")
  bad(function(s) { s$Z0 <- NULL; s }, "Z0")
  bad(function(s) { s$name <- ""; s }, "name")
  bad(function(s) { s$lat <- 120; s }, "lat")
  bad(function(s) { s$lon <- NA_real_; s }, "lon")
  bad(function(s) { s$Z0 <- "2"; s }, "Z0")
  bad(function(s) { s$constituents <- list(M2 = c(1, 2)); s }, "dataframe")
  bad(function(s) { s$constituents$phase <- NULL; s }, "phase")
  bad(function(s) { s$constituents <- s$constituents[0, ]; s }, "no rows")
  bad(function(s) { s$constituents$name[1] <- "P1"; s }, "Unsupported")
  bad(function(s) { s$constituents$name[2] <- "M2"; s }, "more than once")
  bad(function(s) { s$constituents$amplitude[1] <- -1; s }, "amplitude")
  bad(function(s) { s$constituents$phase[1] <- NA; s }, "phase")
})
