#' Internal: categorical raster of the first limiting factor per location
#'
#' @return A list: `raster` (factor SpatRaster named `limiting`), `colours`
#'   (named by level), `table` (counts per level, in locations), `grid`
#'   (logical, whether it was built cell-for-cell).
#' @keywords internal
#' @noRd
.om_limiting_raster <- function(result, n_colours = 4,
                                threshold = .OM_LIMITING_THRESHOLD,
                                method = "auto", resolution = NULL) {
  if (!all(c("lat", "lon", "limiting_factors") %in% names(result))) {
    cli::cli_abort(c(
      "{.arg result} needs {.field lat}, {.field lon} and {.field limiting_factors}.",
      "i" = "Run {.fn predict_oyster} first."
    ))
  }
  excl <- if ("excluded" %in% names(result)) result$excluded else rep(FALSE, nrow(result))
  cl   <- .om_limiting_classes(.om_first_factor(result$limiting_factors),
                               excluded = excl, n_colours = n_colours,
                               threshold = threshold)
  levs  <- names(cl$colours)
  codes <- as.integer(factor(as.character(cl$class), levels = levs))

  tp <- .om_template(result$lon, result$lat, method, resolution)
  r  <- .om_fill(tp, result$lon, result$lat, codes, how = "cell", fun = "min")
  names(r) <- "limiting"
  levels(r) <- data.frame(ID = seq_along(levs), label = levs)
  list(raster = r, colours = cl$colours, table = cl$table, grid = tp$grid)
}


#' Export the limiting-variable map as a categorical GeoTIFF
#'
#' @description
#' Writes a separate single-band categorical GeoTIFF holding, for each
#' location, the first variable listed in `limiting_factors` (the one holding
#' the score down most). The raster carries a raster attribute table, so QGIS
#' and GDAL read the class names. A matching categorical `.qml` style is
#' written beside it, in the package's colourblind-checked limiting palette.
#'
#' Locations with no limiting factor are class "None"; hard-excluded locations
#' are class "Excluded (hard limit)". With more than `n_colours` variables the
#' commonest get a colour each and the rest are folded into one
#' "Other (...)" class that names them.
#'
#' The seven-band file from [export_geotiff()] is not touched.
#'
#' @param result Dataframe returned by [predict_oyster()].
#' @param path Character. Output `.tif` path, for example
#'   `"survey_limiting.tif"`.
#' @param n_colours Integer, at most 4. Number of variables given their own
#'   class.
#' @param threshold Numeric. Score below which a variable counts as limiting.
#'   Only used for the "None" label; the default is the value
#'   [score_locations()] uses.
#' @param method `"auto"` (default), `"grid"` or `"idw"`. Categories are never
#'   interpolated: scattered points are written into the cell that contains
#'   them.
#' @param resolution Cell size in degrees for scattered points; `NULL` picks
#'   one from the point spacing.
#' @param overwrite Logical. Overwrite existing files (default `TRUE`).
#'
#' @return The `.tif` path (invisibly), with the style path as attribute
#'   `"qml"`.
#' @seealso [plot_limiting_map()], [export_geotiff()]
#' @export
#' @examples
#' \donttest{
#' g <- expand.grid(lon = seq(-5.00, -4.96, by = 0.01),
#'                  lat = seq(50.10, 50.14, by = 0.01))
#' g$suitability <- 0.5
#' g$excluded <- FALSE
#' g$limiting_factors <- rep(c("depth", "shear_stress", NA), length.out = nrow(g))
#' out <- file.path(tempdir(), "demo_limiting.tif")
#' export_limiting_raster(g, out)
#' }
export_limiting_raster <- function(result, path, n_colours = 4,
                                   threshold = .OM_LIMITING_THRESHOLD,
                                   method = c("auto", "grid", "idw"),
                                   resolution = NULL, overwrite = TRUE) {
  method <- match.arg(method)
  if (method == "idw") method <- "auto"   # categories are never interpolated
  lim <- .om_limiting_raster(result, n_colours, threshold,
                             if (method == "grid") "grid" else "auto", resolution)

  out_dir <- dirname(path)
  if (!dir.exists(out_dir) && out_dir != ".") dir.create(out_dir, recursive = TRUE)

  terra::writeRaster(lim$raster, filename = path, overwrite = overwrite,
                     datatype = "INT1U", gdal = c("COMPRESS=LZW"))

  qml_path <- sub("\\.tif$", ".qml", path, ignore.case = TRUE)
  if (identical(qml_path, path)) qml_path <- paste0(path, ".qml")
  .om_write_categorical_qml(lim$colours, qml_path)

  cli::cli_inform(c(
    "v" = "Limiting-factor raster: {.file {path}}",
    "v" = "QGIS style:             {.file {qml_path}}",
    "i" = "{length(lim$colours)} class{?es}: {.val {names(lim$colours)}}"
  ))
  attr(path, "qml") <- qml_path
  invisible(path)
}


#' Internal: write a QGIS paletted (categorical) style
#' @keywords internal
#' @noRd
.om_write_categorical_qml <- function(colours, qml_path) {
  esc <- function(x) {
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    gsub("\"", "&quot;", x, fixed = TRUE)
  }
  entries <- sprintf('        <paletteEntry value="%d" color="%s" label="%s" alpha="255"/>',
                     seq_along(colours), unname(colours), esc(names(colours)))
  qml <- paste0('<?xml version="1.0" encoding="UTF-8"?>
<qgis version="3.28" styleCategories="AllStyleCategories">
  <pipe>
    <rasterrenderer opacity="1" alphaBand="-1" band="1" type="paletted" nodataColor="">
      <colorPalette>
', paste(entries, collapse = "\n"), '
      </colorPalette>
    </rasterrenderer>
  </pipe>
  <blendMode>0</blendMode>
  <layerGeometryType>2</layerGeometryType>
</qgis>')
  writeLines(qml, qml_path)
  invisible(qml_path)
}
