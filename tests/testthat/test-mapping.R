library(testthat)

# =============================================================================
# Map rendering: palettes, rasters, exports, plots
# =============================================================================

test_that("QML ramp stops and labels match .om_palette() and the class breaks", {
  tif <- file.path(tempdir(), "pal_test.tif")
  qml <- suppressMessages(export_qml_style(tif))
  x   <- readLines(qml)
  items <- grep("<item ", x, value = TRUE)
  val <- as.numeric(sub('.*value="([^"]+)".*', "\\1", items))
  col <- sub('.*color="([^"]+)".*', "\\1", items)
  pal <- oystermapR:::.om_palette("suitability")

  expect_equal(val, pal$values)
  expect_equal(col, pal$colours)
  expect_equal(val, c(0, 0.20, 0.45, 0.70, 1))
  lab <- sub('.*label="([^"]+)".*', "\\1", items)
  expect_match(lab[2], "0.20"); expect_match(lab[3], "0.45"); expect_match(lab[4], "0.70")
  expect_false(any(grepl("0\\.40|0\\.65", lab)))
})

test_that("class breaks used by score_locations() are the shared constants", {
  expect_equal(unname(oystermapR:::.OM_CLASS_BREAKS), c(0.20, 0.45, 0.70))
  # a one-variable tolerance whose score is 1 - x for x in (0, 1]
  tol <- list(scored = list(depth = list(rank = 1, type = "optimal_range",
                optimal_min = -1, optimal_max = 0, acceptable_max = 1)))
  df <- data.frame(depth = c(0.81, 0.80, 0.56, 0.55, 0.31, 0.30, 0.1),
                   excluded = FALSE)
  out <- score_locations(df, tol)
  expect_equal(out$suitability, c(0.19, 0.20, 0.44, 0.45, 0.69, 0.70, 0.90))
  expect_equal(out$suitability_class,
               c("Very Low", "Low", "Low", "Moderate", "Moderate", "High", "High"))
})

test_that("limiting threshold is a single shared value", {
  expect_equal(oystermapR:::.OM_LIMITING_THRESHOLD, 0.65)
  expect_equal(formals(plot_limiting_map)$threshold, quote(.OM_LIMITING_THRESHOLD))
})

test_that("limiting palette: fixed hexes, top 4 by count, rest folded into Other", {
  pal <- oystermapR:::.om_palette("limiting")
  expect_equal(unname(pal[c("sediment_type", "shear_stress", "chlorophyll_a", "depth",
                            "Other", "None", "Excluded")]),
               c("#2a78d6", "#eda100", "#008300", "#e87ba4", "#8A9AA4", "#F2F4F4", "#3E5361"))
  ff <- c(rep("depth", 5), rep("salinity", 4), rep("shear_stress", 3),
          rep("sediment_type", 2), rep("chlorophyll_a", 1), rep("ph", 1), "", "")
  cl <- oystermapR:::.om_limiting_classes(ff, n_colours = 4)
  expect_equal(cl$colours[["depth"]], pal[["depth"]])
  expect_equal(cl$colours[["shear_stress"]], pal[["shear_stress"]])
  # salinity is not a named variable: it takes the one hex of the four left unused
  expect_equal(cl$colours[["salinity"]], pal[["chlorophyll_a"]])
  other <- grep("^Other", names(cl$colours), value = TRUE)
  expect_match(other, "chlorophyll_a"); expect_match(other, "ph")
  expect_true(any(grepl("^None", names(cl$colours))))
})

test_that("as_suitability_raster on a regular grid: one cell per point, exact values", {
  g <- .map_grid_result()
  r <- as_suitability_raster(g)
  expect_s4_class(r, "SpatRaster")
  expect_equal(terra::ncell(r), nrow(g))
  expect_equal(terra::crs(r, describe = TRUE)$code, "4326")
  cells <- terra::cellFromXY(r, cbind(g$lon, g$lat))
  expect_equal(terra::values(r)[cells, 1], g$suitability)
  expect_error(as_suitability_raster(g[-5, ][g$lon[-5] != g$lon[1], ], method = "grid"), NA)

  # scattered points are not a grid
  s <- g[sample(nrow(g), 60), ]
  s$lon <- s$lon + stats::runif(60, 0, 0.001)
  expect_error(as_suitability_raster(s, method = "grid"), "regular grid")
})

test_that("categorical layers come back as factor rasters with level tables", {
  g <- .map_grid_result()
  r <- as_suitability_raster(g, "limiting_factors")
  expect_true(terra::is.factor(r))
  lv <- terra::levels(r)[[1]]
  first <- oystermapR:::.om_first_factor(g$limiting_factors)
  expect_setequal(lv$label, unique(first[first != ""]))
  rc <- as_suitability_raster(g, "suitability_class")
  expect_true(terra::is.factor(rc))
})

test_that("export_geotiff(method = 'idw') is unchanged from 1.6.1", {
  base <- readRDS(test_path("fixtures", "idw_baseline_1.6.1.rds"))
  csv  <- system.file("extdata", "sample_survey.csv", package = "oystermapR")
  res  <- suppressMessages(predict_oyster(csv, "ostrea_edulis", verbose = FALSE))
  set.seed(1)
  tif <- file.path(tempdir(), "idw_check.tif")
  suppressMessages(export_geotiff(res, tif, resolution = 0.01, contours = FALSE))
  r <- terra::rast(tif)
  expect_equal(terra::nlyr(r), base$nlyr)
  expect_equal(dim(r)[1:2], base$dim)
  expect_equal(names(r), base$names)
  expect_equal(round(terra::values(r[[1]])[, 1], 6), base$band1)
  expect_equal(round(terra::values(r[[4]])[, 1], 3), base$band4)
})

test_that("export_geotiff(method = 'grid') writes cell values with the 7-band contract", {
  g <- .map_grid_result()
  tif <- file.path(tempdir(), "grid_check.tif")
  suppressMessages(export_geotiff(g, tif, method = "grid", contours = FALSE))
  r <- terra::rast(tif)
  expect_equal(names(r), c("suitability", "excluded_mask", "n_observations",
                           "dist_to_nearest_m", "n_layers_scored", "confidence",
                           "insufficient_mask"))
  expect_equal(terra::ncell(r), nrow(g))
  cells <- terra::cellFromXY(r, cbind(g$lon, g$lat))
  expected <- g$suitability; expected[g$excluded] <- 0
  expect_equal(terra::values(r[[1]])[cells, 1], expected, tolerance = 1e-6)
  expect_equal(terra::values(r[[2]])[cells, 1], as.numeric(g$excluded))
  expect_true(all(terra::values(r[[3]])[cells, 1] == 1))
  expect_true(all(terra::values(r[[4]])[cells, 1] == 0))
  # "auto" picks the grid for regular input
  tif2 <- file.path(tempdir(), "grid_auto.tif")
  suppressMessages(export_geotiff(g, tif2, method = "auto", contours = FALSE))
  expect_equal(terra::values(terra::rast(tif2)[[1]])[, 1], terra::values(r[[1]])[, 1])
})

test_that("limiting raster has the expected levels and counts", {
  g <- .map_grid_result()
  out <- file.path(tempdir(), "lim_check_limiting.tif")
  suppressMessages(export_limiting_raster(g, out))
  expect_true(file.exists(out))
  expect_true(file.exists(sub("\\.tif$", ".qml", out)))
  expect_equal(terra::nlyr(terra::rast(out)), 1)

  r  <- terra::rast(out)
  lv <- terra::levels(r)[[1]]
  vals <- terra::values(r)[, 1]
  counts <- table(factor(lv$label[match(vals[!is.na(vals)], lv[[1]])], levels = lv$label))

  first <- oystermapR:::.om_first_factor(g$limiting_factors)
  first[first == ""] <- NA
  exp_var <- table(first[!g$excluded])
  for (v in intersect(names(exp_var), lv$label)) {
    expect_equal(as.integer(counts[[v]]), as.integer(exp_var[[v]]), info = v)
  }
  expect_equal(as.integer(counts[[grep("^Excluded", lv$label, value = TRUE)]]), sum(g$excluded))
  expect_equal(sum(counts), nrow(g))

  # the style carries the palette hexes
  q <- paste(readLines(sub("\\.tif$", ".qml", out)), collapse = "\n")
  expect_match(q, "paletted")
  expect_match(q, "#3E5361")
})

test_that("UTM zone for display is correct in the southern hemisphere and west of Greenwich", {
  expect_equal(oystermapR:::.om_utm_crs(151.2, -33.9), "EPSG:32756")   # Sydney
  expect_equal(oystermapR:::.om_utm_crs(-9.1, 53.1),   "EPSG:32629")   # Galway
  expect_equal(oystermapR:::.om_utm_crs(-70.6, -33.4), "EPSG:32719")   # Santiago
  expect_equal(oystermapR:::.om_utm_crs(-0.1, 51.5),   "EPSG:32630")   # London
  expect_equal(oystermapR:::.om_round_km(2.3), 2)
})

test_that("plot functions return ggplot objects and render to PNG (rank mode)", {
  skip_if_not_installed("ggplot2")
  g <- .map_grid_result()
  p1 <- plot_suitability_map(g, title = "t")
  p2 <- plot_limiting_map(g)
  expect_s3_class(p1, "ggplot"); expect_s3_class(p2, "ggplot")
  f1 <- tempfile(fileext = ".png"); f2 <- tempfile(fileext = ".png")
  expect_error(suppressWarnings(ggplot2::ggsave(f1, p1, width = 5, height = 4, dpi = 72)), NA)
  expect_error(suppressWarnings(ggplot2::ggsave(f2, p2, width = 5, height = 4, dpi = 72)), NA)
  expect_gt(file.size(f1), 2000); expect_gt(file.size(f2), 2000)
  expect_match(p1$labels$caption, "oystermapR .* ostrea_edulis")
  # classes style and scattered points
  expect_s3_class(plot_suitability_map(g, style = "classes", crs = "none"), "ggplot")
  csv <- system.file("extdata", "sample_survey.csv", package = "oystermapR")
  res <- suppressMessages(predict_oyster(csv, "ostrea_edulis", verbose = FALSE))
  expect_s3_class(plot_suitability_map(res), "ggplot")
  expect_s3_class(plot_limiting_map(res), "ggplot")
})

test_that("plot functions work in evidence mode with insufficient-data cells", {
  skip_if_not_installed("ggplot2")
  g <- .map_grid_result(evidence = TRUE)
  expect_true(any(g$suitability_class == "Insufficient data"))
  p1 <- plot_suitability_map(g)
  p2 <- plot_limiting_map(g)
  f <- tempfile(fileext = ".png")
  expect_error(suppressWarnings(ggplot2::ggsave(f, p1, width = 5, height = 4, dpi = 72)), NA)
  expect_error(suppressWarnings(ggplot2::ggsave(f, p2, width = 5, height = 4, dpi = 72)), NA)
  b <- ggplot2::ggplot_build(p1)
  expect_gt(length(b$data), 2)
  p3 <- plot_suitability_map(g, show_excluded = FALSE, show_insufficient = FALSE,
                             scalebar = FALSE, north = FALSE, caption = FALSE)
  expect_s3_class(p3, "ggplot")
})

test_that("plot_suitability_map reads an exported GeoTIFF", {
  skip_if_not_installed("ggplot2")
  g <- .map_grid_result(evidence = TRUE)
  tif <- file.path(tempdir(), "plot_in.tif")
  suppressMessages(export_geotiff(g, tif, method = "grid", contours = FALSE))
  expect_s3_class(plot_suitability_map(tif, style = "classes"), "ggplot")
  expect_s3_class(plot_suitability_map(terra::rast(tif)), "ggplot")
})
