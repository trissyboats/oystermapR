utils::globalVariables(c("x", "y", "value", "cls", "grp"))

# =============================================================================
# Native map rendering: plot_suitability_map(), plot_limiting_map()
# Colours come from .om_palette() (R/map_palettes.R). ggplot2 is in Suggests;
# without it both functions fall back to terra::plot().
# =============================================================================

#' Internal: UTM CRS (as "EPSG:326xx" / "EPSG:327xx") for a lon/lat position
#' @keywords internal
#' @noRd
.om_utm_crs <- function(lon, lat) {
  lon  <- ((lon + 180) %% 360) - 180
  zone <- floor((lon + 180) / 6) + 1
  zone <- min(max(zone, 1), 60)
  sprintf("EPSG:%d", (if (lat >= 0) 32600L else 32700L) + as.integer(zone))
}


#' Internal: pick a round scale-bar length (km) near a target
#' @keywords internal
#' @noRd
.om_round_km <- function(target) {
  if (!is.finite(target) || target <= 0) return(1)
  p <- 10^floor(log10(target))
  cand <- c(1, 2, 5, 10) * p
  cand[which.min(abs(cand - target))]
}


#' Internal: caption text
#' @keywords internal
#' @noRd
.om_caption <- function(species) {
  v <- as.character(utils::packageVersion("oystermapR"))
  if (is.null(species) || is.na(species) || !nzchar(species)) {
    return(paste0("oystermapR ", v))
  }
  paste0("oystermapR ", v, .g(" \u00b7 "), species)
}


#' Internal: normalise any accepted input into display rasters
#'
#' Returns `main` (numeric SpatRaster), `excl`, `insuf` (SpatRaster or NULL),
#' `species`, `grid`.
#' @keywords internal
#' @noRd
.om_map_input <- function(x, mode = c("suitability", "limiting"),
                          n_colours = 4, threshold = .OM_LIMITING_THRESHOLD) {
  mode <- match.arg(mode)

  if (is.character(x) && length(x) == 1L) {
    if (!file.exists(x)) cli::cli_abort("File not found: {.file {x}}")
    x <- terra::rast(x)
  }

  if (inherits(x, "SpatRaster")) {
    if (mode == "limiting") cli::cli_abort("{.fn plot_limiting_map} needs a {.fn predict_oyster} result.")
    nl <- terra::nlyr(x)
    main <- x[[1]]
    excl <- if (nl >= 2 && names(x)[2] == "excluded_mask") x[[2]] else NULL
    insuf <- if (nl >= 7 && names(x)[7] == "insufficient_mask") x[[7]] else NULL
    if (!is.null(insuf)) insuf <- terra::ifel(insuf > 0, 1, NA)
    if (!is.null(excl)) excl <- terra::ifel(excl > 0, 1, NA)
    return(list(main = main, excl = excl, insuf = insuf, species = NULL,
                grid = NA, levels = NULL))
  }

  if (!is.data.frame(x) || !all(c("lat", "lon") %in% names(x))) {
    cli::cli_abort(c(
      "{.arg x} must be a {.fn predict_oyster} result, a path to a GeoTIFF, or a {.cls SpatRaster}."
    ))
  }
  df <- x[!is.na(x$lat) & !is.na(x$lon), , drop = FALSE]
  species <- attr(x, "species")
  excluded <- if ("excluded" %in% names(df)) as.logical(df$excluded) & !is.na(df$excluded) else rep(FALSE, nrow(df))
  insufficient <- if ("suitability_class" %in% names(df)) {
    !is.na(df$suitability_class) & as.character(df$suitability_class) == "Insufficient data"
  } else rep(FALSE, nrow(df))

  tp <- .om_template(df$lon, df$lat, "auto")
  fill_mask <- function(flag) {
    if (!any(flag)) return(NULL)
    r <- .om_fill(tp, df$lon, df$lat, ifelse(flag, 1, NA_real_), how = "cell")
    r
  }

  if (mode == "suitability") {
    if (!"suitability" %in% names(df)) cli::cli_abort("{.arg x} has no {.field suitability} column.")
    v <- ifelse(excluded | insufficient, NA_real_, df$suitability)
    main <- .om_fill(tp, df$lon, df$lat, v, how = "idw")
    lv <- NULL
  } else {
    ff <- .om_first_factor(df$limiting_factors)
    ff[insufficient] <- ""
    cl <- .om_limiting_classes(ff, excluded = excluded,
                               n_colours = n_colours, threshold = threshold)
    levs  <- names(cl$colours)
    codes <- as.integer(factor(as.character(cl$class), levels = levs))
    codes[insufficient] <- NA_integer_
    main <- .om_fill(tp, df$lon, df$lat, codes, how = "cell", fun = "min")
    lv <- cl$colours
    # excluded rows are drawn through the class legend here, not an overlay
    excluded <- rep(FALSE, nrow(df))
  }
  names(main) <- mode
  list(main = main, excl = fill_mask(excluded), insuf = fill_mask(insufficient),
       species = species, grid = tp$grid, levels = lv)
}


#' Internal: project display rasters to a CRS and build plotting data frames
#' @keywords internal
#' @noRd
.om_map_frames <- function(inp, crs = "auto") {
  proj <- NULL
  if (is.character(crs) && length(crs) == 1L && !tolower(crs) %in% c("none", "epsg:4326", "native")) {
    if (tolower(crs) == "auto") {
      e <- terra::ext(inp$main)
      ctr_lon <- mean(c(e[1], e[2])); ctr_lat <- mean(c(e[3], e[4]))
      src_ll <- isTRUE(terra::is.lonlat(inp$main))
      proj <- if (src_ll) .om_utm_crs(ctr_lon, ctr_lat) else NULL
    } else {
      proj <- crs
    }
  }

  prep <- function(r) {
    if (is.null(r)) return(NULL)
    if (!is.null(proj)) r <- terra::project(r, proj, method = "near")
    r
  }
  main  <- prep(inp$main)
  excl  <- prep(inp$excl)
  insuf <- prep(inp$insuf)
  projected <- !is.null(proj) || !isTRUE(terra::is.lonlat(main))

  # keep the plot light on very large rasters
  if (terra::ncell(main) > 2.5e6) {
    f <- ceiling(sqrt(terra::ncell(main) / 2.5e6))
    main  <- terra::aggregate(main, f, fun = "modal", na.rm = TRUE)
    if (!is.null(excl))  excl  <- terra::aggregate(excl,  f, fun = "max", na.rm = TRUE)
    if (!is.null(insuf)) insuf <- terra::aggregate(insuf, f, fun = "max", na.rm = TRUE)
  }

  sc <- if (projected) 1000 else 1
  to_df <- function(r) {
    if (is.null(r)) return(NULL)
    d <- as.data.frame(r, xy = TRUE, na.rm = TRUE)
    if (nrow(d) == 0) return(NULL)
    names(d)[3] <- "value"
    # snap to the cell lattice so geom_raster sees exactly even spacing
    e <- terra::ext(r); rs <- terra::res(r)
    d$x <- (e[1] + (round((d$x - e[1]) / rs[1] - 0.5) + 0.5) * rs[1]) / sc
    d$y <- (e[3] + (round((d$y - e[3]) / rs[2] - 0.5) + 0.5) * rs[2]) / sc
    d
  }

  # outline of the data extent: any non-NA cell in any layer
  any_r <- !is.na(main)
  if (!is.null(excl))  any_r <- any_r | !is.na(excl)
  if (!is.null(insuf)) any_r <- any_r | !is.na(insuf)
  any_r <- terra::ifel(any_r, 1, NA)
  outline <- NULL
  try({
    poly <- terra::as.polygons(any_r, dissolve = TRUE)
    g <- terra::geom(poly)
    if (nrow(g) > 0) {
      outline <- data.frame(x = g[, "x"] / sc, y = g[, "y"] / sc,
                            grp = paste(g[, "geom"], g[, "part"], g[, "hole"]))
    }
  }, silent = TRUE)

  e <- terra::ext(main)
  list(dx = terra::res(main)[1] / sc, dy = terra::res(main)[2] / sc,
       main = to_df(main), excl = to_df(excl), insuf = to_df(insuf),
       outline = outline, projected = projected,
       xlim = c(e[1], e[2]) / sc, ylim = c(e[3], e[4]) / sc,
       lat_mid = if (projected) NA_real_ else mean(c(e[3], e[4])))
}


#' Internal: scale bar + north arrow annotation layers (ggplot2)
#' @keywords internal
#' @noRd
.om_map_furniture <- function(fr, scalebar = TRUE, north = TRUE, base_size = 12) {
  layers <- list()
  w <- diff(fr$xlim); h <- diff(fr$ylim)
  txt <- base_size * 0.28   # geom_text size units (mm)
  col <- "#1a1a1a"

  if (isTRUE(scalebar)) {
    km_per_unit <- if (fr$projected) 1 else 111.32 * cos(fr$lat_mid * pi / 180)
    width_km <- w * km_per_unit
    len_km   <- .om_round_km(0.2 * width_km)
    len      <- len_km / km_per_unit
    x0 <- fr$xlim[1] + 0.04 * w
    y0 <- fr$ylim[1] + 0.05 * h
    tick <- 0.012 * h
    layers <- c(layers, list(
      ggplot2::annotate("rect", xmin = x0 - 0.015 * w, xmax = x0 + len + 0.015 * w,
                        ymin = y0 - 0.03 * h, ymax = y0 + 0.095 * h,
                        fill = "white", alpha = 0.7),
      ggplot2::annotate("segment", x = x0, xend = x0 + len, y = y0, yend = y0,
                        linewidth = 0.9, colour = col),
      ggplot2::annotate("segment", x = c(x0, x0 + len), xend = c(x0, x0 + len),
                        y = y0 - tick, yend = y0 + tick, linewidth = 0.9, colour = col),
      ggplot2::annotate("text", x = x0 + len / 2, y = y0 + 2.2 * tick,
                        label = paste(format(len_km, trim = TRUE, scientific = FALSE), "km"),
                        size = txt, colour = col, vjust = 0)
    ))
  }

  if (isTRUE(north)) {
    ax <- fr$xlim[2] - 0.05 * w
    ay <- fr$ylim[2] - 0.17 * h
    ah <- 0.09 * h; aw <- 0.025 * w
    layers <- c(layers, list(
      ggplot2::annotate("polygon",
                        x = c(ax, ax - aw, ax + aw), y = c(ay + ah, ay, ay),
                        fill = col, colour = col),
      ggplot2::annotate("text", x = ax, y = ay + ah + 0.015 * h, label = "N",
                        size = txt * 1.2, colour = col, vjust = 0, fontface = "bold")
    ))
  }
  layers
}


#' Internal: a cell layer; tiles for modest sizes (robust to gaps in the
#' lattice), geom_raster when there are very many cells.
#' @keywords internal
#' @noRd
.om_cell_layer <- function(fr, data, mapping, fill = NULL) {
  args <- list(data = data, mapping = mapping)
  if (!is.null(fill)) args$fill <- fill
  if (nrow(data) > 3e5) return(do.call(ggplot2::geom_raster, args))
  args$width <- fr$dx
  args$height <- fr$dy
  do.call(ggplot2::geom_tile, args)
}


#' Internal: the shared ggplot builder for both map functions
#' @keywords internal
#' @noRd
.om_map_ggplot <- function(fr, fill_layer, show_excluded, show_insufficient,
                           scalebar, north, title, subtitle, caption_txt,
                           base_size, fill_name = NULL) {

  p <- ggplot2::ggplot() + fill_layer

  nodata_cols <- character(0)
  pal <- .om_palette("classes")
  if (isTRUE(show_insufficient) && !is.null(fr$insuf)) {
    p <- p + .om_cell_layer(fr, fr$insuf, ggplot2::aes(x = x, y = y),
                                fill = pal[["Insufficient data"]])
    nodata_cols <- c(nodata_cols, "Insufficient data" = pal[["Insufficient data"]])
  }
  if (isTRUE(show_excluded) && !is.null(fr$excl)) {
    p <- p + .om_cell_layer(fr, fr$excl, ggplot2::aes(x = x, y = y),
                                fill = pal[["Excluded"]])
    nodata_cols <- c(nodata_cols, "Excluded" = pal[["Excluded"]])
  }

  # legend entries for the flat overlays: invisible points keyed by colour
  if (length(nodata_cols) > 0) {
    key <- data.frame(x = NA_real_, y = NA_real_,
                      cls = factor(names(nodata_cols), levels = names(nodata_cols)))
    p <- p +
      ggplot2::geom_point(data = key, ggplot2::aes(x = x, y = y, colour = cls),
                          shape = 15, size = 4, na.rm = TRUE) +
      ggplot2::scale_colour_manual(values = nodata_cols, name = "Not scored",
                                   drop = FALSE) +
      ggplot2::guides(colour = ggplot2::guide_legend(order = 2,
                        override.aes = list(shape = 15, size = 5)))
  }

  if (!is.null(fr$outline)) {
    p <- p + ggplot2::geom_path(data = fr$outline,
                                ggplot2::aes(x = x, y = y, group = grp),
                                colour = "#1a1a1a", linewidth = 0.25)
  }

  p <- p + .om_map_furniture(fr, scalebar, north, base_size)

  if (fr$projected) {
    p <- p + ggplot2::coord_fixed(xlim = fr$xlim, ylim = fr$ylim, expand = FALSE) +
      ggplot2::labs(x = "Easting (km)", y = "Northing (km)")
  } else {
    p <- p + ggplot2::coord_fixed(ratio = 1 / cos(fr$lat_mid * pi / 180),
                                  xlim = fr$xlim, ylim = fr$ylim, expand = FALSE) +
      ggplot2::labs(x = "Longitude", y = "Latitude")
  }

  p + ggplot2::labs(title = title, subtitle = subtitle, caption = caption_txt) +
    ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(panel.grid = ggplot2::element_line(colour = "#e5e8e8", linewidth = 0.2),
                   plot.caption = ggplot2::element_text(colour = "#5d6d7e", size = base_size * 0.7),
                   plot.title = ggplot2::element_text(face = "bold"),
                   legend.position = "right")
}


#' Internal: terra fallback when ggplot2 is not installed
#' @keywords internal
#' @noRd
.om_map_terra <- function(inp, kind, colours, title) {
  pal <- .om_palette("classes")
  if (kind == "suitability") {
    sp <- .om_palette("suitability")
    terra::plot(inp$main, col = grDevices::colorRampPalette(sp$colours)(100),
                range = c(0, 1), main = title %||% "Suitability")
  } else {
    r <- inp$main
    terra::plot(r, col = unname(colours), type = "classes",
                levels = names(colours), main = title %||% "Limiting factor")
  }
  if (!is.null(inp$insuf)) terra::plot(inp$insuf, col = pal[["Insufficient data"]], add = TRUE, legend = FALSE)
  if (!is.null(inp$excl))  terra::plot(inp$excl,  col = pal[["Excluded"]], add = TRUE, legend = FALSE)
  invisible(NULL)
}


#' Map suitability scores
#'
#' @description
#' Draws a publication-ready suitability map without any hand-written plotting
#' code. The map is projected to the local UTM zone (axes in km, so degrees of
#' longitude are not stretched), hard-excluded cells are drawn solid dark
#' slate with a legend entry, locations the model declined to classify
#' (`"Insufficient data"`, evidence weighting) are drawn light grey with a
#' legend entry, and a thin line marks the outline of the data. A scale bar
#' and a north arrow are drawn in-house; no extra packages are needed.
#'
#' Cells are drawn exactly as supplied when `x` is a regular grid; scattered
#' survey points are interpolated with the inverse-distance weighting used by
#' [export_geotiff()]. Colours are shared with the QGIS styles and the PDF
#' report.
#'
#' The ggplot object is returned invisibly so it can be passed to
#' [ggplot2::ggsave()] or [save_map()]; at the console it is also printed.
#' Without \pkg{ggplot2} the function falls back to [terra::plot()] with the
#' same palette and returns `NULL` invisibly.
#'
#' @param x A [predict_oyster()] result, the path to a GeoTIFF written by
#'   [export_geotiff()], or a `SpatRaster` (a 7-band export is read as band
#'   layout; any other raster is drawn from its first layer).
#' @param style `"continuous"` (default) for the yellow to dark-red ramp, or
#'   `"classes"` for the four suitability classes.
#' @param show_excluded Logical. Draw hard-excluded cells (default `TRUE`).
#' @param show_insufficient Logical. Draw insufficient-data cells (default
#'   `TRUE`).
#' @param crs `"auto"` (default) projects to the local UTM zone for display;
#'   `"none"` keeps longitude/latitude; or give any CRS string.
#' @param scalebar,north Logical. Draw the scale bar and north arrow.
#' @param title,subtitle Optional character strings.
#' @param caption `TRUE` (default) adds "oystermapR <version> - <species>"
#'   (species is known when `x` came from [predict_oyster()]); `FALSE` omits it;
#'   a string replaces it.
#' @param base_size Base font size passed to the ggplot theme (default 12).
#'
#' @return A `ggplot` object (invisibly).
#' @seealso [plot_limiting_map()], [as_suitability_raster()], [save_map()]
#' @export
#' @examples
#' \donttest{
#' g <- expand.grid(lon = seq(-9.20, -9.00, by = 0.005),
#'                  lat = seq(53.10, 53.20, by = 0.005))
#' g$suitability <- pmin(1, pmax(0, 0.5 + 0.4 * sin(g$lon * 80) * cos(g$lat * 90)))
#' g$excluded    <- g$suitability < 0.12
#' p <- plot_suitability_map(g, title = "Demo grid")
#' }
plot_suitability_map <- function(x,
                                 style             = c("continuous", "classes"),
                                 show_excluded     = TRUE,
                                 show_insufficient = TRUE,
                                 crs               = "auto",
                                 scalebar          = TRUE,
                                 north             = TRUE,
                                 title             = NULL,
                                 subtitle          = NULL,
                                 caption           = TRUE,
                                 base_size         = 12) {
  style <- match.arg(style)
  inp   <- .om_map_input(x, "suitability")

  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    cli::cli_inform("{.pkg ggplot2} not installed; drawing with {.fn terra::plot}.")
    return(.om_map_terra(inp, "suitability", NULL, title))
  }

  fr  <- .om_map_frames(inp, crs)
  if (is.null(fr$main) && is.null(fr$excl) && is.null(fr$insuf)) {
    cli::cli_abort("Nothing to draw: no non-missing cells.")
  }
  sp  <- .om_palette("suitability")
  cls <- .om_palette("classes")

  if (style == "continuous") {
    fill_layer <- list(
      if (!is.null(fr$main)) .om_cell_layer(fr, fr$main, ggplot2::aes(x = x, y = y, fill = value)),
      ggplot2::scale_fill_gradientn(
        colours = sp$colours, values = sp$values, limits = c(0, 1),
        breaks = sp$values, labels = c("0", "0.20", "0.45", "0.70", "1.00"),
        name = "Suitability",
        guide = ggplot2::guide_colourbar(order = 1, barheight = 8, ticks.colour = "white"))
    )
  } else {
    br <- c(-Inf, unname(.OM_CLASS_BREAKS), Inf)
    lv <- c("Very Low", "Low", "Moderate", "High")
    d  <- fr$main
    if (!is.null(d)) d$cls <- cut(d$value, br, labels = lv, right = FALSE)
    fill_layer <- list(
      if (!is.null(d)) .om_cell_layer(fr, d, ggplot2::aes(x = x, y = y, fill = cls)),
      ggplot2::scale_fill_manual(values = cls[lv], breaks = lv, drop = FALSE,
                                 name = "Suitability class",
                                 guide = ggplot2::guide_legend(order = 1))
    )
  }
  fill_layer <- Filter(Negate(is.null), fill_layer)

  cap <- if (isTRUE(caption)) .om_caption(inp$species) else if (is.character(caption)) caption else NULL
  p <- .om_map_ggplot(fr, fill_layer, show_excluded, show_insufficient,
                      scalebar, north, title, subtitle, cap, base_size)
  if (interactive()) print(p)
  invisible(p)
}


#' Map the limiting variable
#'
#' @description
#' Categorical map of the first variable listed in `limiting_factors` at each
#' location, that is, the variable holding the score down most. Cells with no
#' listed factor are "None (all scores >= threshold)" and hard-excluded cells
#' are "Excluded (hard limit)". With more than `n_colours` limiting variables
#' the commonest get one colour each (the fixed colourblind-checked palette)
#' and the rest are folded into one "Other (...)" class that names them.
#'
#' Takes the same display arguments as [plot_suitability_map()]. Regular grids
#' are drawn cell for cell.
#'
#' @param result A [predict_oyster()] result.
#' @param n_colours Integer, at most 4. Variables given their own colour.
#' @param threshold Score below which a variable counts as limiting. Used for
#'   the "None" label only; the default is read from the value
#'   [score_locations()] uses.
#' @inheritParams plot_suitability_map
#'
#' @return A `ggplot` object (invisibly).
#' @seealso [export_limiting_raster()], [plot_suitability_map()]
#' @export
#' @examples
#' \donttest{
#' g <- expand.grid(lon = seq(-9.20, -9.00, by = 0.005),
#'                  lat = seq(53.10, 53.20, by = 0.005))
#' g$suitability <- 0.5
#' g$excluded <- FALSE
#' g$limiting_factors <- rep(c("depth", "shear_stress", NA), length.out = nrow(g))
#' p <- plot_limiting_map(g)
#' }
plot_limiting_map <- function(result,
                              n_colours         = 4,
                              threshold         = .OM_LIMITING_THRESHOLD,
                              show_excluded     = TRUE,
                              show_insufficient = TRUE,
                              crs               = "auto",
                              scalebar          = TRUE,
                              north             = TRUE,
                              title             = NULL,
                              subtitle          = NULL,
                              caption           = TRUE,
                              base_size         = 12) {
  if (!"limiting_factors" %in% names(result)) {
    cli::cli_abort(c("{.arg result} has no {.field limiting_factors} column.",
                     "i" = "Run {.fn predict_oyster} first."))
  }
  inp <- .om_map_input(result, "limiting", n_colours, threshold)
  cols <- inp$levels

  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    cli::cli_inform("{.pkg ggplot2} not installed; drawing with {.fn terra::plot}.")
    return(.om_map_terra(inp, "limiting", cols, title))
  }

  fr <- .om_map_frames(inp, crs)
  d  <- fr$main
  if (is.null(d)) cli::cli_abort("Nothing to draw: no non-missing cells.")
  d$cls <- factor(names(cols)[round(d$value)], levels = names(cols))
  excl_lab <- grep("^Excluded", names(cols), value = TRUE)
  if (!isTRUE(show_excluded) && length(excl_lab) > 0) d <- d[d$cls != excl_lab, , drop = FALSE]

  fill_layer <- list(
    .om_cell_layer(fr, d, ggplot2::aes(x = x, y = y, fill = cls)),
    ggplot2::scale_fill_manual(values = cols, breaks = names(cols), drop = FALSE,
                               name = "Limiting variable",
                               guide = ggplot2::guide_legend(order = 1))
  )
  cap <- if (isTRUE(caption)) .om_caption(inp$species) else if (is.character(caption)) caption else NULL
  p <- .om_map_ggplot(fr, fill_layer, FALSE, show_insufficient,
                      scalebar, north, title, subtitle, cap, base_size)
  if (interactive()) print(p)
  invisible(p)
}
