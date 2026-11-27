#' Internal: detect whether lat/lon points form a regular grid
#'
#' Regular means: unique x and y positions are evenly spaced (allowing missing
#' cells, so gaps of whole multiples of the step), and no two points share a
#' cell, and at least `min_fill` of the lattice is occupied. The last test
#' matters: scattered coordinates rounded to a few decimals all sit on a very
#' fine lattice that is almost entirely empty, and are not a grid.
#' Returns a list with `regular`, the x/y steps and the grid dimensions.
#' @keywords internal
#' @noRd
.om_grid_info <- function(lon, lat, tol = 1e-4, min_fill = 0.1) {
  no <- list(regular = FALSE)
  ok <- !is.na(lon) & !is.na(lat)
  if (sum(ok) < 4) return(no)
  lon <- lon[ok]; lat <- lat[ok]

  axis_step <- function(v) {
    u <- sort(unique(round(v, 9)))
    if (length(u) < 2) return(NULL)
    d    <- diff(u)
    step <- min(d)
    if (step <= 0) return(NULL)
    k <- d / step
    if (any(abs(k - round(k)) > tol * pmax(1, k))) return(NULL)
    list(step = step, min = u[1], n = as.integer(round((u[length(u)] - u[1]) / step)) + 1L)
  }
  gx <- axis_step(lon)
  gy <- axis_step(lat)
  if (is.null(gx) || is.null(gy)) return(no)

  ix <- round((round(lon, 9) - gx$min) / gx$step)
  iy <- round((round(lat, 9) - gy$min) / gy$step)
  if (anyDuplicated(cbind(ix, iy)) > 0) return(no)
  if (length(ix) / (as.numeric(gx$n) * gy$n) < min_fill) return(no)

  list(regular = TRUE, xstep = gx$step, ystep = gy$step, nx = gx$n, ny = gy$n)
}


#' Internal: IDW search radius used by [export_geotiff()] when none is given
#' (5x the median nearest-neighbour spacing of up to 300 sampled points).
#' @keywords internal
#' @noRd
.idw_auto_radius <- function(lon, lat) {
  n_pts    <- length(lon)
  samp_idx <- if (n_pts > 300) sample.int(n_pts, 300) else seq_len(n_pts)
  s_lon    <- lon[samp_idx]
  s_lat    <- lat[samp_idx]
  nn_dists <- vapply(seq_along(samp_idx), function(i) {
    dx <- s_lon[i] - s_lon[-i]
    dy <- s_lat[i] - s_lat[-i]
    min(sqrt(dx^2 + dy^2))
  }, numeric(1))
  med_nn <- stats::median(nn_dists, na.rm = TRUE)
  max(0.001, min(0.03, med_nn * 5))
}


#' Internal: choose grid vs IDW and build the template for a set of points
#' @keywords internal
#' @noRd
.om_template <- function(lon, lat, method = c("auto", "grid", "idw"),
                         resolution = NULL, crs = "EPSG:4326") {
  method <- match.arg(method)
  info   <- .om_grid_info(lon, lat)
  if (method == "grid" && !info$regular) {
    cli::cli_abort(c(
      "{.code method = \"grid\"} needs lat/lon on a regular grid.",
      "i" = "Use {.code method = \"idw\"} or {.code \"auto\"} for scattered points."
    ))
  }
  use_grid <- method == "grid" || (method == "auto" && info$regular)

  if (use_grid) {
    ext <- terra::ext(min(lon) - info$xstep / 2, max(lon) + info$xstep / 2,
                      min(lat) - info$ystep / 2, max(lat) + info$ystep / 2)
    tmpl <- terra::rast(ext, ncols = info$nx, nrows = info$ny, crs = crs)
    return(list(grid = TRUE, template = tmpl, info = info))
  }

  if (is.null(resolution)) {
    nn <- .idw_auto_radius(lon, lat) / 5
    resolution <- max(nn / 2, 1e-5)
    span <- max(diff(range(lon)), diff(range(lat)), 1e-4)
    resolution <- max(resolution, span / 1500)   # keep the raster under ~2M cells
  }
  buffer <- resolution * 2
  ext <- terra::ext(min(lon) - buffer, max(lon) + buffer,
                    min(lat) - buffer, max(lat) + buffer)
  list(grid = FALSE, template = terra::rast(ext, resolution = resolution, crs = crs),
       info = info, resolution = resolution)
}


#' Internal: fill a template with one value per point
#'
#' Grid templates are filled cell-for-cell (no interpolation). Otherwise
#' `how = "idw"` interpolates, `how = "cell"` writes each point into the cell
#' that contains it (used for masks and categories).
#' @keywords internal
#' @noRd
.om_fill <- function(tp, lon, lat, v, how = c("idw", "cell"), idw_power = 2,
                     idw_max_dist = NULL, fun = "max") {
  how <- match.arg(how)
  r <- tp$template
  keep <- !is.na(v) & !is.na(lon) & !is.na(lat)

  if (tp$grid || how == "cell") {
    cells <- terra::cellFromXY(r, cbind(lon[keep], lat[keep]))
    out <- rep(NA_real_, terra::ncell(r))
    if (tp$grid) {
      out[cells] <- v[keep]
    } else {
      agg <- tapply(v[keep], cells, fun)
      out[as.integer(names(agg))] <- as.numeric(agg)
    }
    terra::values(r) <- out
    return(r)
  }

  if (is.null(idw_max_dist)) idw_max_dist <- .idw_auto_radius(lon[keep], lat[keep])
  terra::values(r) <- .idw_interpolate(lon[keep], lat[keep], v[keep], r,
                                       power = idw_power, max_dist = idw_max_dist)
  r
}


#' Make a raster from any column of a suitability result
#'
#' @description
#' Turns a [predict_oyster()] result into a `SpatRaster` (EPSG:4326) for any
#' column: `suitability`, a `score_<variable>` column, `confidence`,
#' `n_layers_scored`, and so on.
#'
#' * If the lat/lon values form a **regular grid**, the raster is built
#'   directly from them with no interpolation (`method = "grid"`, and what
#'   `"auto"` picks). Cell values equal the input values.
#' * Otherwise numeric layers are interpolated with the same inverse-distance
#'   weighting as [export_geotiff()] (`method = "idw"`).
#' * Categorical layers (`suitability_class`, `limiting_factors`, or any
#'   character/factor column) come back as a **factor raster** with a level
#'   table. For `limiting_factors` the first listed factor is used. Scattered
#'   points are written into the cell that contains them rather than
#'   interpolated.
#'
#' @param result Dataframe returned by [predict_oyster()].
#' @param layer Character. Name of the column to rasterise (default
#'   `"suitability"`).
#' @param method `"auto"` (default), `"grid"` or `"idw"`.
#' @param resolution Numeric or `NULL`. Cell size in degrees for the IDW path;
#'   ignored for grids. `NULL` picks a size from the point spacing.
#'
#' @return A `SpatRaster` with one layer named `layer`.
#' @seealso [plot_suitability_map()], [export_geotiff()]
#' @export
#' @examples
#' # A small regular grid of made-up scores
#' g <- expand.grid(lon = seq(-5.00, -4.96, by = 0.01),
#'                  lat = seq(50.10, 50.14, by = 0.01))
#' g$suitability <- seq(0, 1, length.out = nrow(g))
#' g$excluded    <- FALSE
#' r <- as_suitability_raster(g)
#' terra::ncell(r) == nrow(g)
as_suitability_raster <- function(result,
                                  layer      = "suitability",
                                  method     = c("auto", "grid", "idw"),
                                  resolution = NULL) {
  method <- match.arg(method)
  if (!all(c("lat", "lon") %in% names(result))) {
    cli::cli_abort("{.arg result} needs {.field lat} and {.field lon} columns.")
  }
  if (!layer %in% names(result)) {
    cli::cli_abort("Column {.field {layer}} not found in {.arg result}.")
  }

  lon <- result$lon
  lat <- result$lat
  v   <- result[[layer]]
  if (layer == "limiting_factors") v <- .om_first_factor(v)

  tp <- .om_template(lon, lat, method, resolution)

  if (is.character(v) || is.factor(v)) {
    v <- as.character(v)
    v[!is.na(v) & v == ""] <- NA_character_
    levs <- sort(unique(v[!is.na(v)]))
    if (layer == "suitability_class") {
      pal  <- names(.om_palette("classes"))
      levs <- c(intersect(pal, levs), setdiff(levs, pal))
    }
    codes <- match(v, levs)
    r <- .om_fill(tp, lon, lat, codes, how = "cell", fun = "min")
    names(r) <- layer
    levels(r) <- data.frame(ID = seq_along(levs), label = levs)
    return(r)
  }

  v <- as.numeric(v)
  r <- .om_fill(tp, lon, lat, v, how = "idw")
  names(r) <- layer
  r
}
