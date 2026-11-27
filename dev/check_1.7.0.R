# Smoke test for oystermapR 1.7.0. Run from the package root:
#   Rscript dev/check_1.7.0.R
# Maps, PDFs, check_results.csv and check_results.md go to
# dev/check_1.7.0_output/. Bulky intermediates go to a temp directory.

suppressPackageStartupMessages(pkgload::load_all(".", quiet = TRUE))
set.seed(170)
ns  <- asNamespace("oystermapR")
out <- file.path("dev", "check_1.7.0_output")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
tmp <- file.path(tempdir(), "om170"); dir.create(tmp, showWarnings = FALSE)

results <- list()
check <- function(section, name, expr) {
  res <- tryCatch({
    v <- suppressMessages(suppressWarnings(force(expr)))
    list(ok = TRUE, detail = if (is.character(v)) paste(v, collapse = "; ") else "")
  }, error = function(e) list(ok = FALSE, detail = gsub("\\s+", " ", conditionMessage(e))))
  results[[length(results) + 1]] <<- data.frame(
    section = section, check = name,
    result = if (res$ok) "PASS" else "FAIL", detail = res$detail)
  cat(if (res$ok) "PASS " else "FAIL ", section, " | ", name,
      if (nzchar(res$detail)) paste0("  [", res$detail, "]"), "\n", sep = "")
}
need <- function(cond, msg) if (!isTRUE(cond)) stop(msg, call. = FALSE)
quiet <- function(x) suppressMessages(suppressWarnings(x))

# ---- Data ---------------------------------------------------------------------
galway <- utils::read.csv("sample_galway_bay_realistic.csv")
sample_csv <- system.file("extdata", "sample_survey.csv", package = "oystermapR")
bay    <- utils::read.csv(sample_csv)
# every 4th row and column of the Galway lattice: 2,500 scattered-style points
g_sub <- galway[galway$lat %in% sort(unique(galway$lat))[seq(1, 200, 4)] &
                galway$lon %in% sort(unique(galway$lon))[seq(1, 200, 4)], ]
species_ids <- names(get(".species_tolerances", envir = ns, inherits = TRUE))

# exact regular grid with distinct values in every cell
grid <- expand.grid(lon = -9.20 + 0.002 * (0:29), lat = 53.10 + 0.002 * (0:19))
grid$depth       <- 2 + 10 * stats::runif(nrow(grid))
grid$temperature <- 12 + 8 * stats::runif(nrow(grid))
grid$salinity    <- 26 + 10 * stats::runif(nrow(grid))
grid$dissolved_oxygen <- 5 + 4 * stats::runif(nrow(grid))
grid$date        <- "2025-06-15"
grid_res <- quiet(predict_oyster(grid, "ostrea_edulis"))

rank_res <- quiet(predict_oyster(g_sub, "ostrea_edulis"))

# evidence-weighted result with deliberately thin coverage in the western third
ev_input <- g_sub
thin <- ev_input$lon < stats::quantile(ev_input$lon, 0.33)
ev_input$temperature[thin] <- NA
ev_input$salinity[thin] <- NA
ev_input$dissolved_oxygen[thin] <- NA
ev_input$depth_m[ev_input$lat > stats::quantile(ev_input$lat, 0.97)] <- 60
rel <- c(depth = 0.93, temperature = 0.9, salinity = 0.85,
         dissolved_oxygen = 0.7, current_velocity = 0.6, turbidity = 0.5)
ev_res <- quiet(predict_oyster(ev_input, "ostrea_edulis",
                               weighting = "evidence", reliability = rel))

# ---- Core / 1.6.x ---------------------------------------------------------------
check("core", "full Galway sample (40,000 rows) predicts in rank mode", {
  r <- quiet(predict_oyster(galway, "ostrea_edulis"))
  need(nrow(r) == nrow(galway), "row count changed")
  need(all(r$suitability >= 0 & r$suitability <= 1, na.rm = TRUE), "score outside [0,1]")
  paste(names(table(r$suitability_class)), table(r$suitability_class), collapse = ", ")
})

for (sp in c("ostrea_edulis", "magallana_gigas", "crassostrea_virginica")) {
  check("core", paste("rank mode on package sample:", sp), {
    r <- quiet(predict_oyster(sample_csv, sp))
    need(nrow(r) == nrow(bay), "row count changed")
    need(all(r$suitability >= 0 & r$suitability <= 1, na.rm = TRUE), "score outside [0,1]")
    need(!"confidence" %in% names(r), "rank result has confidence")
    sprintf("mean %.3f, %d excluded", mean(r$suitability[!r$excluded]), sum(r$excluded))
  })
}

# 1.5.0 comparison: run the tagged 1.5.0 source in a separate R process
old_dir <- file.path(tmp, "v150"); dir.create(old_dir, showWarnings = FALSE)
no_hv <- bay[, !names(bay) %in% c("substrate_hardness", "current_velocity")]
no_hvd <- no_hv[, names(no_hv) != "depth"]
saveRDS(list(a = no_hv, b = no_hvd, ids = species_ids), file.path(tmp, "cmp_in.rds"))
writeLines(c(
  "a <- commandArgs(TRUE)",
  "suppressPackageStartupMessages(pkgload::load_all(a[1], quiet = TRUE))",
  "i <- readRDS(a[2])",
  "run <- function(d, s) tryCatch(suppressMessages(suppressWarnings(",
  "  as.data.frame(predict_oyster(d, s))[, c('suitability','suitability_class','excluded')])),",
  "  error = function(e) conditionMessage(e))",
  "saveRDS(list(a = sapply(i$ids, run, d = i$a, simplify = FALSE),",
  "             b = sapply(i$ids, run, d = i$b, simplify = FALSE)), a[3])"
), file.path(tmp, "run_old.R"))
system(sprintf("git archive v1.5.0 | tar -x -C %s", shQuote(old_dir)))
system2("Rscript", c(shQuote(file.path(tmp, "run_old.R")), shQuote(old_dir),
                     shQuote(file.path(tmp, "cmp_in.rds")),
                     shQuote(file.path(tmp, "cmp_out.rds"))),
        stdout = FALSE, stderr = FALSE)

check("core", "rank mode without hardness/velocity matches 1.5.0 (all species)", {
  old <- readRDS(file.path(tmp, "cmp_out.rds"))
  # 1.6.1 also honours hard_max for depth in these two profiles (see NEWS)
  depth_fix <- c("ostrea_angasi", "crassostrea_iredalei")
  bad <- character(0); skipped <- character(0); n <- 0
  for (sp in species_ids) {
    key <- if (sp %in% depth_fix) "b" else "a"
    o <- old[[key]][[sp]]
    if (is.character(o)) { skipped <- c(skipped, paste0(sp, " (1.5.0: ", o, ")")); next }
    new <- quiet(predict_oyster(if (key == "a") no_hv else no_hvd, sp))
    same <- isTRUE(all.equal(o$suitability, new$suitability)) &&
      identical(as.character(o$suitability_class), as.character(new$suitability_class)) &&
      identical(as.logical(o$excluded), as.logical(new$excluded))
    if (!same) bad <- c(bad, sp)
    n <- n + 1
  }
  need(n > 0, "1.5.0 produced no results")
  need(!length(bad), paste("differs for:", paste(bad, collapse = ", ")))
  c(sprintf("%d species identical (angasi and iredalei compared without depth)", n),
    if (length(skipped)) paste("not comparable:", paste(skipped, collapse = ", ")))
})

check("core", "evidence mode: canonical columns promoted, rank result kept", {
  need(all(c("suitability_rank", "suitability_evidence", "confidence") %in% names(ev_res)), "columns missing")
  i <- !ev_res$excluded
  need(identical(ev_res$suitability[i], ev_res$suitability_evidence[i]), "suitability not promoted")
  need(identical(ev_res$suitability_class[i], ev_res$suitability_class_evidence[i]), "class not promoted")
  need(isTRUE(all.equal(ev_res$suitability_rank, rank_res$suitability)) ||
       sum(!is.na(ev_res$suitability_rank)) > 0, "suitability_rank empty")
})
check("core", "evidence mode: 'Insufficient data' appears where coverage is low", {
  n <- sum(ev_res$suitability_class == "Insufficient data")
  need(n > 0, "class absent")
  sprintf("%d of %d rows", n, nrow(ev_res))
})
check("core", "evidence mode: confidence in [0,1], NA for Excluded rows", {
  need(any(ev_res$excluded), "no excluded rows to test")
  need(all(is.na(ev_res$confidence[ev_res$excluded])), "excluded row has confidence")
  v <- ev_res$confidence[!ev_res$excluded]
  need(!anyNA(v) && all(v >= 0 & v <= 1 + 1e-9), "confidence outside [0,1]")
  sprintf("%d excluded rows", sum(ev_res$excluded))
})

check("core", "area_summary(): Insufficient data surveyed but not suitable", {
  a <- quiet(area_summary(ev_res, cell_size_m = 10, verbose = FALSE))
  cs <- a$class_summary
  n_ins <- cs$n_points[cs$class == "Insufficient data"]
  need(n_ins > 0, "no insufficient rows")
  need(abs(a$total[["surveyed_area_m2"]] - nrow(ev_res) * 100) < 1, "surveyed area omits rows")
  need(abs(a$total[["suitable_area_m2"]] -
           100 * sum(ev_res$suitability_class %in% c("High", "Moderate"))) < 1,
       "suitable area is not High + Moderate")
  sprintf("surveyed %.0f m2, suitable %.0f m2, insufficient %d cells",
          a$total[["surveyed_area_m2"]], a$total[["suitable_area_m2"]], n_ins)
})

check("scorer", "hard ground scores above soft, all species", {
  bad <- character(0); n <- 0
  for (sp in species_ids) {
    p <- get_species_tolerances(sp)$scored$substrate_hardness
    if (is.null(p)) next
    n <- n + 1
    hard <- ns$.score_numeric(mean(c(p$optimal_min, p$optimal_max)), p)
    soft <- ns$.score_numeric(0.05, p)
    if (!(hard > soft && hard == 1)) bad <- c(bad, sp)
  }
  need(n == 17, paste("only", n, "species have substrate_hardness"))
  need(!length(bad), paste(bad, collapse = ", "))
  "17 species"
})
check("scorer", "current_velocity reaches 0 at hard_max, not before", {
  bad <- character(0); n <- 0
  for (sp in species_ids) {
    p <- get_species_tolerances(sp)$scored$current_velocity
    if (is.null(p) || is.null(p$hard_max)) next
    n <- n + 1
    s <- function(x) ns$.score_numeric(x, p)
    below <- vapply(seq(p$optimal_max, p$hard_max - 1e-3, length.out = 200), s, numeric(1))
    if (!(all(below > 0) && s(p$hard_max) == 0 && s(p$hard_max + 0.01) == 0)) bad <- c(bad, sp)
  }
  need(n > 0, "no species with hard_max")
  need(!length(bad), paste(bad, collapse = ", "))
  paste(n, "species with a hard_max")
})

check("evidence", "evidence_coverage() and evidence_weights()", {
  tol <- get_species_tolerances("ostrea_edulis")
  cv <- evidence_coverage(tol, observed = names(rel))
  w  <- evidence_weights(rank_res, rel, tol)
  need(inherits(cv, "evidence_coverage"), "coverage class")
  need(inherits(w, "evidence_weights"), "weights class")
  need(abs(sum(w$weights) - 1) < 1e-8, "weights do not sum to 1")
  utils::capture.output(print(cv), print(w))
  sprintf("coverage %.3f", cv$coverage)
})
check("evidence", "weight_table_md()", {
  md <- weight_table_md(ev_res)
  writeLines(md, file.path(out, "weight_table.md"))
  need(length(md) > 5, "table too short")
})
check("evidence", "layer_reproducibility()", {
  base <- grid[, c("lat", "lon", "depth", "salinity")]
  pass <- function(id) transform(base, line_id = id,
    depth = depth + stats::rnorm(nrow(base), 0, 0.3),
    salinity = salinity + stats::rnorm(nrow(base), 0, 1))
  r <- layer_reproducibility(rbind(pass("A"), pass("B")), cell_size_m = 20)
  utils::capture.output(print(r))
})

# ---- Mapping -------------------------------------------------------------------
cell_values <- function(r, d) terra::extract(r, cbind(d$lon, d$lat))

check("raster", "scattered points are interpolated (IDW)", {
  r <- as_suitability_raster(rank_res)
  need(!ns$.om_grid_info(rank_res$lon, rank_res$lat)$regular, "sample unexpectedly regular")
  need(terra::ncell(r) > nrow(rank_res), "raster not finer than the points")
  v <- terra::values(r)[, 1]
  need(all(v >= 0 & v <= 1, na.rm = TRUE) && any(!is.na(v)), "values out of range")
  sprintf("%d x %d cells", terra::nrow(r), terra::ncol(r))
})
check("raster", "regular grid is reproduced cell for cell", {
  r <- as_suitability_raster(grid_res)
  need(terra::ncell(r) == nrow(grid_res), "cell count differs")
  need(max(abs(cell_values(r, grid_res)[, 1] - grid_res$suitability)) < 1e-6, "values differ")
})
check("raster", "categorical column returns a factor raster", {
  r <- as_suitability_raster(grid_res, "suitability_class")
  need(terra::is.factor(r), "not a factor raster")
  got <- as.character(cell_values(r, grid_res)[, 1])
  need(identical(got, as.character(grid_res$suitability_class)), "labels differ")
})

for (m in c("idw", "grid", "auto")) {
  check("geotiff", sprintf("export_geotiff(method = '%s'): 7 bands", m), {
    d <- grid_res
    f <- file.path(tmp, paste0("g_", m, ".tif"))
    export_geotiff(d, f, method = m, resolution = 0.001, contours = FALSE)
    r <- terra::rast(f)
    need(terra::nlyr(r) == 7, "band count")
    need(names(r)[6] == "confidence" && names(r)[7] == "insufficient_mask", "bands 6/7")
    if (m %in% c("grid", "auto")) {
      want <- ifelse(d$excluded, 0, d$suitability)
      need(max(abs(cell_values(r[[1]], d)[, 1] - want)) < 1e-6, "band 1 differs from input")
    }
    paste(names(r), collapse = ", ")
  })
}
check("geotiff", "evidence export fills bands 6 and 7", {
  f <- file.path(tmp, "evidence.tif")
  export_geotiff(ev_res, f, resolution = 0.001, contours = FALSE)
  r <- terra::rast(f)
  need(terra::nlyr(r) == 7, "band count")
  need(any(!is.na(terra::values(r[[6]]))), "confidence empty")
  need(any(terra::values(r[[7]]) == 1, na.rm = TRUE), "insufficient mask empty")
})
check("geotiff", "export_qml_style(): stops 0.20/0.45/0.70 and insufficient overlay", {
  f <- file.path(tmp, "evidence.tif")
  q <- export_qml_style(f)
  txt <- readLines(q)
  stops <- as.numeric(sub('.*item value="([^"]+)".*', "\\1", grep("item value=", txt, value = TRUE)))
  need(all(c(0.2, 0.45, 0.7) %in% round(stops, 4)), paste("stops:", paste(stops, collapse = " ")))
  ov <- attr(q, "overlay")
  need(file.exists(ov) && grepl("_insufficient\\.qml$", ov), "overlay missing")
  need(any(grepl('band="7"', readLines(ov))), "overlay not on band 7")
  paste("stops", paste(stops, collapse = " "))
})
check("geotiff", "export_limiting_raster(): categorical GeoTIFF, RAT and .qml", {
  f <- file.path(tmp, "limiting.tif")
  p <- export_limiting_raster(grid_res, f)
  r <- terra::rast(f)
  need(terra::is.factor(r), "no category table on re-read")
  need(nrow(terra::levels(r)[[1]]) >= 1, "empty table")
  need(file.exists(attr(p, "qml")) && any(grepl('type="paletted"', readLines(attr(p, "qml")))), "qml")
  paste(terra::levels(r)[[1]][, 2], collapse = " / ")
})

# ---- Plots ---------------------------------------------------------------------
png_open <- function(f) grDevices::png(file.path(out, f), width = 1600, height = 1150, res = 150)
nonblank <- function(f) need(file.exists(f) && file.size(f) > 8000, paste("blank or missing:", basename(f)))
# warnings such as "Removed n rows" mean data did not reach the page
draws_all <- function(p, f) {
  png_open(basename(f)); on.exit(grDevices::dev.off())
  lost <- character(0)
  withCallingHandlers(print(p), warning = function(w) {
    lost <<- c(lost, conditionMessage(w)); invokeRestart("muffleWarning") })
  need(!any(grepl("Removed [0-9]+ rows", lost)), paste(lost, collapse = " "))
}

maps <- list(
  suitability_galway  = function() plot_suitability_map(rank_res, title = "Galway: suitability (IDW)"),
  suitability_classes = function() plot_suitability_map(grid_res, style = "classes", title = "Grid: classes"),
  suitability_evidence = function() plot_suitability_map(ev_res, title = "Galway: evidence weighting"),
  limiting_galway     = function() plot_limiting_map(rank_res, title = "Galway: limiting variable"),
  confidence_galway   = function() plot_confidence_map(ev_res, title = "Galway: confidence"),
  variable_scores     = function() plot_variable_scores(rank_res)
)
plots <- list()
for (nm in names(maps)) {
  check("plots", paste("ggplot2:", nm), {
    p <- maps[[nm]]()
    need(inherits(p, "ggplot"), "not a ggplot")
    f <- file.path(out, paste0(nm, ".png"))
    draws_all(p, f)
    nonblank(f)
    plots[[nm]] <- p
  })
}
for (preset in c("a4", "a1_poster_panel", "slide")) {
  check("plots", paste("save_map() preset", preset), {
    f <- file.path(out, paste0("save_map_", preset, ".png"))
    save_map(plots$suitability_galway, f, preset = preset,
             dpi = if (preset == "a1_poster_panel") 80 else 120)
    nonblank(f)
  })
}

# ggplot2 masked: for this script's process only, make requireNamespace() report
# ggplot2 as absent. The original is restored below.
real_require <- base::requireNamespace
set_require <- function(f) {
  unlockBinding("requireNamespace", .BaseNamespaceEnv)
  assign("requireNamespace", f, envir = .BaseNamespaceEnv)
  lockBinding("requireNamespace", .BaseNamespaceEnv)
}
set_require(function(package, ..., quietly = TRUE) {
  if (identical(as.character(package)[1], "ggplot2")) return(FALSE)
  real_require(package, ..., quietly = quietly)
})

for (nm in c("suitability_galway", "suitability_classes", "suitability_evidence", "limiting_galway")) {
  check("plots", paste("ggplot2 masked (terra fallback):", nm), {
    f <- file.path(out, paste0(nm, "_terra_fallback.png"))
    png_open(basename(f))
    msgs <- character(0)
    p <- withCallingHandlers(maps[[nm]](),
      message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") })
    grDevices::dev.off()
    need(is.null(p), "returned a plot object, so the mask did not apply")
    need(any(grepl("not installed", msgs)), "no fallback message")
    nonblank(f)
  })
}
needs_gg <- list(
  plot_confidence_map  = function() plot_confidence_map(ev_res),
  plot_variable_scores = function() plot_variable_scores(rank_res),
  "save_map(a4)"       = function() save_map(plots$suitability_galway, file.path(tmp, "x.png"), "a4"),
  "save_map(a1_poster_panel)" = function() save_map(plots$suitability_galway, file.path(tmp, "x.png"), "a1_poster_panel"),
  "save_map(slide)"    = function() save_map(plots$suitability_galway, file.path(tmp, "x.png"), "slide"),
  generate_summary_pdf = function() generate_summary_pdf(grid_res, file.path(tmp, "x.pdf"), open = FALSE)
)
for (nm in names(needs_gg)) {
  check("plots", paste("ggplot2 masked: clear 'needs ggplot2' error from", nm), {
    msg <- tryCatch({ needs_gg[[nm]](); "" }, error = function(e) conditionMessage(e))
    need(grepl("ggplot2", msg), paste("got:", msg))
  })
}
check("plots", "ggplot2 masked: plot_tolerance() base-graphics fallback", {
  f <- file.path(out, "tolerance_base_fallback.png")
  png_open(basename(f)); plot_tolerance("ostrea_edulis", "current_velocity"); grDevices::dev.off()
  nonblank(f)
})
set_require(real_require)

check("plots", "plot_confidence_map() errors on a rank-mode result", {
  msg <- tryCatch({ plot_confidence_map(rank_res); "" }, error = function(e) conditionMessage(e))
  need(grepl("rank-weighted", msg), paste("got:", msg))
})

check("tolerance", "narrow width: every species and variable renders", {
  f <- file.path(tmp, "narrow.png"); n <- 0
  grDevices::png(f, width = 2.6, height = 3, units = "in", res = 90)
  on.exit(grDevices::dev.off())
  for (sp in species_ids) for (v in names(get_species_tolerances(sp)$scored)) {
    plot_tolerance(sp, v); n <- n + 1
  }
  paste(n, "plots")
})
check("tolerance", "curve zero points match the scorer", {
  bad <- character(0); n <- 0
  grDevices::pdf(NULL); on.exit(grDevices::dev.off())
  for (sp in species_ids) {
    sc <- get_species_tolerances(sp)$scored
    for (v in names(sc)) {
      pr <- sc[[v]]
      if (!identical(pr$type, "optimal_range") && !identical(pr$type, "seasonal")) next
      p <- plot_tolerance(sp, v, n_steps = 2000L)
      line <- NULL
      for (ly in p$layers) if (inherits(ly$geom, "GeomLine")) line <- ly$data
      pr$type <- "optimal_range"
      want <- vapply(line$x, ns$.score_numeric, numeric(1), params = pr)
      b <- ns$.om_bounds(pr)
      pos <- line$x[line$score > 0]
      step <- diff(range(line$x)) / 1999
      lo_ok <- ns$.score_numeric(b$lo - step, pr) == 0 && min(pos) >= b$lo - step
      hi_ok <- abs(max(pos) - b$abs_hi) <= step * 1.01
      if (!isTRUE(all.equal(line$score, want)) || !lo_ok || !hi_ok) bad <- c(bad, paste(sp, v))
      n <- n + 1
    }
  }
  need(!length(bad), paste(utils::head(bad, 8), collapse = ", "))
  paste(n, "curves")
})
check("tolerance", "narrow example saved for viewing", {
  grDevices::png(file.path(out, "tolerance_narrow.png"), width = 3.2, height = 3.4, units = "in", res = 150)
  plot_tolerance("ostrea_edulis", "current_velocity"); grDevices::dev.off()
})

sparse_res <- quiet(predict_oyster(sample_csv, "ostrea_edulis"))
check("raster", "package sample (scattered, 4 dp) is interpolated, not gridded", {
  need(!ns$.om_grid_info(sparse_res$lon, sparse_res$lat)$regular, "classed as a regular grid")
})
check("plots", "ggplot2: variable_scores on scattered points drops nothing", {
  draws_all(plot_variable_scores(sparse_res), file.path(out, "variable_scores_sparse.png"))
})
for (case in list(list("dense", rank_res), list("sparse", sparse_res),
                  list("grid", grid_res), list("evidence", ev_res))) {
  check("pdf", sprintf("generate_summary_pdf(): %s result (%d points)", case[[1]], nrow(case[[2]])), {
    f <- file.path(out, paste0("summary_", case[[1]], ".pdf"))
    generate_summary_pdf(case[[2]], f, open = FALSE, verbose = FALSE)
    nonblank(f)
  })
}

check("core", "result carries a 'species' attribute", {
  need(identical(attr(rank_res, "species"), "ostrea_edulis"), "rank")
  need(identical(attr(ev_res, "species"), "ostrea_edulis"), "evidence")
})

# ---- Tide ----------------------------------------------------------------------
tide_in <- bay
tide_in$date <- paste(tide_in$date, sprintf("%02d:30:00", seq_len(nrow(bay)) %% 24))

check("tide", "auto_tidal_correct() on package sample (built-in port)", {
  o <- auto_tidal_correct(tide_in, datetime_col = "date", verbose = FALSE)
  need("tidal_height_pred_m" %in% names(o), "no prediction; no port within range")
  need(all(is.finite(o$tidal_height_pred_m)), "non-finite heights")
  need(max(abs(o$depth - pmax(o$depth_raw_m - o$tidal_height_pred_m, 0))) < 1e-3, "sign/arithmetic")
  need(identical(o$depth_raw_m, tide_in$depth), "raw depths changed")
  r <- predict_oyster(o, "ostrea_edulis")
  need(nrow(r) == nrow(o), "predict on corrected data failed")
  sprintf("heights %.2f to %.2f m", min(o$tidal_height_pred_m), max(o$tidal_height_pred_m))
})
check("tide", "auto_tidal_correct() on package sample with date-only stamps", {
  o <- auto_tidal_correct(bay, datetime_col = "date", verbose = FALSE)
  need(all(is.finite(o$tidal_height_pred_m)), "non-finite heights")
})
check("tide", "auto_tidal_correct() with port_override and tz", {
  st <- list(name = "Placeholder station", lat = 22.3, lon = 39.1, Z0 = 0.5,
             constituents = data.frame(name = c("M2", "S2", "K1", "O1"),
               amplitude = c(0.10, 0.03, 0.03, 0.02), phase = c(100, 130, 150, 140)))
  o <- auto_tidal_correct(tide_in, port_override = st, tz = "Asia/Riyadh", verbose = FALSE)
  need(all(abs(o$tidal_height_pred_m - 0.5) <= 0.2), "heights outside Z0 +/- sum of amplitudes")
  need(max(abs(o$depth - pmax(o$depth_raw_m - o$tidal_height_pred_m, 0))) < 1e-3, "arithmetic")
})

# ---- Report --------------------------------------------------------------------
tab <- do.call(rbind, results)
utils::write.csv(tab, file.path(out, "check_results.csv"), row.names = FALSE)
writeLines(c(
  sprintf("# oystermapR %s smoke check, %s", utils::packageVersion("oystermapR"), Sys.Date()),
  "", sprintf("**%d PASS, %d FAIL**", sum(tab$result == "PASS"), sum(tab$result == "FAIL")),
  "", "| Section | Check | Result | Detail |", "|---|---|---|---|",
  sprintf("| %s | %s | %s | %s |", tab$section, tab$check, tab$result,
          gsub("|", "/", tab$detail, fixed = TRUE))
), file.path(out, "check_results.md"))
cat(sprintf("\n%d PASS, %d FAIL\n", sum(tab$result == "PASS"), sum(tab$result == "FAIL")))
if (any(tab$result == "FAIL")) quit(status = 1)
