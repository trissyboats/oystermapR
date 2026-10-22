#' Internal: single source for every map colour in the package
#'
#' @description
#' [export_qml_style()], the mapping functions and [generate_summary_pdf()] all
#' read their colours from here, so a QGIS style, a ggplot map and the PDF
#' report agree.
#'
#' * `"suitability"`: continuous yellow to dark-red ramp. Stops sit at the real
#'   class breaks (see `.OM_CLASS_BREAKS`), so the labels match the classes.
#' * `"classes"`: one colour per suitability class, plus Excluded and
#'   Insufficient data.
#' * `"limiting"`: fixed hexes for the four most common limiting variables
#'   (colourblind-checked), plus Other, None and Excluded.
#' * `"confidence"`: sequential ramp for the 0-1 confidence band.
#'
#' @param type One of `"suitability"`, `"classes"`, `"limiting"`,
#'   `"confidence"`.
#' @return For `"suitability"` and `"confidence"` a list with `values`,
#'   `colours` and `labels`. For `"classes"` and `"limiting"` a named character
#'   vector of hex colours.
#' @keywords internal
#' @noRd
.om_palette <- function(type = c("suitability", "classes", "limiting", "confidence")) {
  type <- match.arg(type)

  switch(type,
    suitability = {
      br <- c(0, unname(.OM_CLASS_BREAKS), 1)
      list(
        values  = br,
        colours = c("#ffffcc", "#fed976", "#fd8d3c", "#e31a1c", "#800026"),
        labels  = c("0", "0.20 Low", "0.45 Moderate", "0.70 High", "1.00")
      )
    },
    classes = c(
      "Very Low"          = "#fff3b0",
      "Low"               = "#fed976",
      "Moderate"          = "#fd8d3c",
      "High"              = "#bd0026",
      "Excluded"          = "#3E5361",
      "Insufficient data" = "#D0D3D4"
    ),
    limiting = c(
      "sediment_type" = "#2a78d6",
      "shear_stress"  = "#eda100",
      "chlorophyll_a" = "#008300",
      "depth"         = "#e87ba4",
      "Other"         = "#8A9AA4",
      "None"          = "#F2F4F4",
      "Excluded"      = "#3E5361"
    ),
    confidence = list(
      values  = c(0, 0.25, 0.5, 0.75, 1),
      colours = c("#eff3ff", "#bdd7e7", "#6baed6", "#3182bd", "#08519c"),
      labels  = c("0", "0.25", "0.50", "0.75", "1.00")
    )
  )
}


#' Internal: assign limiting-variable colours and fold the rest into "Other"
#'
#' Takes the first limiting factor per location. The four most frequent
#' variables get a colour each (the fixed hex when the variable is one of the
#' four named in the palette, otherwise the next unused hex of the four).
#' Everything else is folded into one "Other (a, b, ...)" class.
#'
#' @param first_factor Character vector, one per location; `NA` or `""` where
#'   no factor is listed.
#' @param excluded Logical vector, same length.
#' @param n_colours Integer, number of named variable classes (default 4).
#' @param threshold Score threshold used to define "None" (for the label).
#' @return A list: `class` (factor, one per location), `colours` (named
#'   character vector keyed by the factor levels), `table` (data.frame of
#'   counts).
#' @keywords internal
#' @noRd
.om_limiting_classes <- function(first_factor, excluded = NULL, n_colours = 4,
                                 threshold = .OM_LIMITING_THRESHOLD) {
  pal <- .om_palette("limiting")
  n   <- length(first_factor)
  if (is.null(excluded)) excluded <- rep(FALSE, n)
  excluded <- as.logical(excluded) & !is.na(excluded)

  ff <- as.character(first_factor)
  ff[is.na(ff) | ff == ""] <- NA_character_
  is_var <- !excluded & !is.na(ff)

  counts <- sort(table(ff[is_var]), decreasing = TRUE)
  n_colours <- min(n_colours, 4L)
  top    <- names(counts)[seq_len(min(n_colours, length(counts)))]
  rest   <- setdiff(names(counts), top)

  named  <- names(pal)[1:4]
  var_col <- character(0)
  for (v in top) if (v %in% named) var_col[v] <- pal[[v]]
  spare <- setdiff(unname(pal[named]), unname(var_col))
  for (v in setdiff(top, names(var_col))) {
    var_col[v] <- spare[1]
    spare <- spare[-1]
  }
  var_col <- var_col[top]   # frequency order

  none_lab  <- .g(sprintf("None (all scores \u2265 %s)", format(threshold)))
  excl_lab  <- "Excluded (hard limit)"
  other_lab <- if (length(rest) > 0) sprintf("Other (%s)", paste(rest, collapse = ", ")) else NULL

  lab <- rep(none_lab, n)
  lab[is_var] <- ifelse(ff[is_var] %in% top, ff[is_var], other_lab)
  lab[excluded] <- excl_lab

  levs <- c(top, other_lab, none_lab, excl_lab)
  cols <- c(var_col,
            if (!is.null(other_lab)) stats::setNames(pal[["Other"]], other_lab),
            stats::setNames(pal[["None"]], none_lab),
            stats::setNames(pal[["Excluded"]], excl_lab))
  names(cols) <- levs
  lab <- factor(lab, levels = levs)
  keep <- levs[levs %in% unique(as.character(lab))]
  list(class   = factor(as.character(lab), levels = keep),
       colours = cols[keep],
       table   = as.data.frame(table(class = factor(as.character(lab), levels = keep)),
                               responseName = "n", stringsAsFactors = FALSE))
}


#' Internal: first listed limiting factor per row
#' @keywords internal
#' @noRd
.om_first_factor <- function(limiting_factors) {
  x <- as.character(limiting_factors)
  x[is.na(x)] <- ""
  trimws(sub(",.*$", "", x))
}
