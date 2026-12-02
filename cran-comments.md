## R CMD check results

0 errors | 0 warnings | 3 notes

### Note 1: Package suggested but not available for checking: 'oce'

`oce` is listed in `Suggests` and is used only in `read_rdi_adcp()`, whose
examples are wrapped in `\dontrun{}`. The package is available on CRAN but is
not available on all check platforms. The dependency is genuinely optional and
the package functions correctly without it.

### Note 2: unable to verify current time

Standard infrastructure note on some check servers; not related to package code.

### Note 3: HTML validation of the manual (local macOS only)

`checking HTML version of manual` reports "<main> is not recognized" and similar
for every generated help page. It comes from the system `tidy` on macOS being
older than the HTML5 that R's help pages use; it is not caused by package
content and does not appear for packages checked on CRAN's Linux machines.

## Test environments

- Local macOS 26.6.2 (aarch64-apple-darwin20), R version 4.4.2 (2024-10-31),
  `R CMD check --as-cran` on the built tarball
- win-builder, R 4.6.2 (2026-10-29 ucrt): Status OK
- win-builder, R Under development (2026-11-17 r90926 ucrt): Status OK

## Submission notes

This is version 1.7.0, an update from 1.6.0, the version currently on CRAN.
Version 1.6.1 (scoring fixes) was not released to CRAN and is included here.
See NEWS.md for details.

**New, and additive.**

- Mapping functions: `plot_suitability_map()`, `plot_limiting_map()`,
  `plot_variable_scores()`, `plot_confidence_map()`, `save_map()`,
  `as_suitability_raster()` and `export_limiting_raster()`.
- `export_geotiff()` gains `method = c("idw", "grid", "auto")`; the default is
  the previous behaviour.
- `auto_tidal_correct()` gains `tz` and `port_override`.

New arguments are appended after the existing ones, so positional calls are
unaffected. There are no new dependencies of any kind: `Imports` and `Suggests`
are unchanged from 1.6.0, and `ggplot2` stays in `Suggests`.

**Changed behaviour of existing functions.** These are corrections.

- Tidal correction: `correct_to_chart_datum()` added the tidal height instead of
  subtracting it. `auto_tidal_correct()` also used a wrong epoch value for the
  lunar node and a wrong O1 equilibrium argument, and could drop the time of day
  when parsing some timestamp formats. Depths corrected by earlier versions
  should be recomputed; NEWS.md says so prominently.
- Tidal constants: the 31-port table used by `auto_tidal_correct()` did not match
  tide gauge data and is replaced by 316 gauges adapted from TICON-4
  (<doi:10.17882/109129>, CC BY 4.0; see `inst/COPYRIGHTS`), stored in
  `R/sysdata.rda` (54 KB). Gauge names, the datum (now approximate Lowest
  Astronomical Tide) and the output of `tidal_port_info()` change, which affects
  `add_intertidal_flag()` too.
- Scoring: `substrate_hardness` was inverted, and the `hard_max`, `tidal_max`
  and `min_for_food` limits were ignored for optimal-range variables.
  Suitability scores change for affected inputs.
- `read_generic_csv()` dropped `ph`, `alkalinity` and `omega_aragonite`
  columns; they are now kept and scored.
- `read_generic_csv()` kept only the date, so later tidal correction assumed
  12:00. It now also returns a `depth_time` column (when the file has depths and
  dates), which `auto_tidal_correct()` uses. It also returned `date = NA` for
  most cells that averaged several readings; the date is now kept.
- `plot_tolerance()` no longer errors for `fishing_intensity`.
- `generate_summary_pdf()`: the histogram's top bin is now drawn, and dense or
  gridded results are drawn with the new map function.
- `export_qml_style()`: the colour-ramp stops now sit at the class breaks.

Reverse dependencies: none on CRAN.
