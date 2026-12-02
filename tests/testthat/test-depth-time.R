# Time of day through the readers, so that auto_tidal_correct() does not
# predict every tide at 12:00

.read_rows <- function(df, ...) {
  f <- tempfile(fileext = ".csv")
  utils::write.csv(df, f, row.names = FALSE, na = "")
  read_generic_csv(f, verbose = FALSE, ...)
}

.pings <- function(times, depth, lat = 56.41, lon = -5.48) {
  data.frame(lat = lat, lon = lon, depth = depth, datetime = times,
             stringsAsFactors = FALSE)
}

.correct <- function(df, ...) {
  suppressWarnings(auto_tidal_correct(df, verbose = FALSE, ...))
}

# the reference answer: heights for individual readings
.ping_heights <- function(times, ...) {
  .correct(data.frame(lat = 56.41, lon = -5.48, depth = 20, date = times),
           ...)$tidal_height_pred_m
}

test_that("read_generic_csv() output is corrected at the time of day, not noon", {
  times <- c("2024-06-15 10:30:00", "2024-06-15 16:30:00")
  x <- .read_rows(.pings(times, 10, lat = c(56.41, 56.42)), min_obs = 1)
  expect_identical(x$date, rep("2024-06-15", 2))
  expect_identical(x$depth_time, times)
  expect_equal(.correct(x)$tidal_height_pred_m, .ping_heights(times),
               tolerance = 1e-3)
  expect_equal(.correct(x, datetime_col = "depth_time")$depth,
               .correct(x)$depth)
})

test_that("an averaged cell gets the same depth as correcting every reading first", {
  # two visits, 6 h apart, unequal numbers of readings
  times <- c("2024-06-15 07:00:05", "2024-06-15 07:00:35", "2024-06-15 07:01:10",
             "2024-06-15 13:10:00")
  depth <- c(20.1, 20.2, 20.0, 23.0)
  x <- .read_rows(.pings(times, depth))
  expect_equal(nrow(x), 1)

  each <- .correct(data.frame(lat = 56.41, lon = -5.48, depth = depth, date = times))
  out  <- .correct(x)
  # within the one-minute grouping of readings
  expect_equal(out$depth, mean(each$depth), tolerance = 5e-4)
  expect_equal(out$tidal_height_pred_m, mean(each$tidal_height_pred_m),
               tolerance = 5e-3)
  # one time for the whole cell would be wrong
  expect_gt(abs(out$tidal_height_pred_m - .ping_heights(times[1])), 0.1)
})

test_that("readings without a depth do not count towards the cell's tide", {
  x <- .read_rows(.pings(c("2024-06-15 07:00:00", "2024-06-15 13:00:00",
                           "2024-06-15 13:00:20"), c(10, NA, NA)))
  expect_identical(x$depth_time, "2024-06-15 07:00:00")
})

test_that("depth_time keeps UTC offsets, and tz applies to times without one", {
  stamp <- "2024-06-15T10:30:00+01:00"
  x <- .read_rows(.pings(stamp, 10), min_obs = 1)
  expect_identical(x$depth_time, stamp)
  expect_equal(.correct(x)$tidal_height_pred_m,
               .ping_heights("2024-06-15 09:30:00"))

  y <- .read_rows(.pings("2024-06-15 10:30:00", 10), min_obs = 1)
  expect_equal(.correct(y, tz = "Europe/London")$tidal_height_pred_m,
               .ping_heights("2024-06-15 09:30:00"))
})

test_that("cells without usable times of day fall back to date, with a warning", {
  x <- .read_rows(.pings("2024-06-15", 10), min_obs = 1)
  expect_true(is.na(x$depth_time))
  expect_warning(auto_tidal_correct(x, verbose = TRUE) |> suppressMessages(),
                 "date-only")
  expect_equal(.correct(x)$tidal_height_pred_m,
               .ping_heights("2024-06-15 12:00:00"))

  # one unreadable timestamp: no partial mean
  y <- .read_rows(.pings(c("2024-06-15 07:00:00", "", "2024-06-15 07:00:30"), 10))
  expect_true(is.na(y$depth_time))
})

test_that("no depth_time without both depth and date", {
  ctd <- data.frame(lat = 56.41, lon = -5.48, temperature = 12,
                    datetime = "2024-06-15 09:00:00")
  expect_false("depth_time" %in% names(.read_rows(ctd, min_obs = 1)))
  expect_false("depth_time" %in%
                 names(.read_rows(data.frame(lat = 56, lon = -5, depth = 3), min_obs = 1)))
})

test_that("read_generic_csv() keeps the date of a cell whose mean is off the grid", {
  x <- .read_rows(.pings(rep("2024-06-15", 2), 10, lat = c(56.41001, 56.41002)),
                  min_obs = 2)
  expect_identical(x$date, "2024-06-15")
})

test_that("stack_surveys() combines depth times with equal weight per survey", {
  a <- .read_rows(.pings(c("2024-06-15 07:00:00", "2024-06-15 07:00:20",
                           "2024-06-15 07:00:40"), 20))
  b <- .read_rows(.pings("2024-06-16 14:00:00", 23), min_obs = 1)
  s <- stack_surveys(a, b, verbose = FALSE)
  expect_equal(nrow(s), 1)
  expect_equal(s$depth, 21.5)
  expect_equal(.correct(s)$tidal_height_pred_m,
               mean(.ping_heights(c("2024-06-15 07:00:20", "2024-06-16 14:00:00"))),
               tolerance = 1e-3)

  # stacking a stack keeps the weights it was given
  s2 <- stack_surveys(s, b, verbose = FALSE)
  h  <- .ping_heights(c("2024-06-15 07:00:20", "2024-06-16 14:00:00"))
  expect_equal(.correct(s2)$tidal_height_pred_m, sum(h * c(0.25, 0.75)),
               tolerance = 2e-3)
})

test_that("stack_surveys() accepts a survey saved without depth_time", {
  a   <- .read_rows(.pings("2024-06-15 07:00:00", 20), min_obs = 1)
  old <- a
  old$depth_time <- NULL
  old$date <- "2024-06-16"
  s <- stack_surveys(old, a, verbose = FALSE)
  expect_equal(.correct(s)$tidal_height_pred_m,
               mean(.ping_heights(c("2024-06-16 12:00:00", "2024-06-15 07:00:00"))),
               tolerance = 1e-3)
})

test_that("merge_sensor_data() takes depth_time from the dataset that supplies depth", {
  adcp  <- data.frame(lat = 56.41, lon = -5.48, date = "2024-06-14",
                      current_speed = 0.4)
  bathy <- .read_rows(.pings("2024-06-15 16:30:00", 10), min_obs = 1)
  m <- merge_sensor_data(adcp = adcp, bathy = bathy, verbose = FALSE)
  expect_identical(m$depth_time, "2024-06-15 16:30:00")
  expect_equal(.correct(m)$tidal_height_pred_m,
               .ping_heights("2024-06-15 16:30:00"))

  # the first dataset supplies depth but has no times: another sensor's
  # depth_time must not be attached to it
  chart <- data.frame(lat = 56.41, lon = -5.48, depth = 8)
  m2 <- merge_sensor_data(chart = chart, bathy = bathy, verbose = FALSE)
  expect_equal(m2$depth, 8)
  expect_false("depth_time" %in% names(m2))
})
