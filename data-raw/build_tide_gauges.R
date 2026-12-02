# Build R/sysdata.rda (the tide gauge table used by auto_tidal_correct()) from
# TICON-4.
#
# Source: Hart-Davis M, Dettmering D, Seitz F (2025). TICON-4: TIdal CONstants
#   based on GESLA-4 sea-level records. SEANOE. doi:10.17882/109129 (CC BY 4.0)
#   File: https://www.seanoe.org/data/00980/109129/data/122848.csv (about 45 MB;
#   not stored in this repository).
#
# Run from the package root:
#   Rscript data-raw/build_tide_gauges.R path/to/TICON_4.csv

args <- commandArgs(TRUE)
if (length(args) != 1) stop("Usage: Rscript data-raw/build_tide_gauges.R TICON_4.csv")

pkg <- new.env()
sys.source("R/tidal_correction.R", envir = pkg)
constituents <- names(pkg$.sigma_deg_hr)

x <- utils::read.csv(args[1], check.names = FALSE, stringsAsFactors = FALSE)
x$source <- sub("^gesla4\\.", "", x$gesla_source)

# ---- Filters -----------------------------------------------------------------
# CMEMS, UZ, CV: the GESLA licence table asks users to contact these providers
#   before consultancy use.
# WSV: at Cuxhaven and Helgoland these records differ by about 45 degrees in M2
#   from other records of the same site, which suggests a time-base error.
# RWS (recent Rijkswaterstaat series): differs by 11-17 degrees in M2 from the
#   historical RWS series of the same sites (RWS_HIST), which agree with the
#   independent CMEMS copies checked at Hoek van Holland and Vlissingen.
excluded_sources <- c("CMEMS", "UZ", "CV", "WSV", "RWS")

x <- x[x$lat >= 34 & x$lat <= 72 & x$lon >= -25 & x$lon <= 32 &
         x$type == "Coastal" & !x$source %in% excluded_sources &
         x$years_of_obs >= 3 &
         as.integer(substr(x$end_date, 7, 10)) >= 2000 &
         x$con %in% constituents, ]

gauges <- unique(x[, c("tide_gauge_name", "source", "lat", "lon", "country",
                       "years_of_obs", "start_date", "end_date",
                       "record_quality")])
stopifnot(!anyDuplicated(gauges$tide_gauge_name))

complete <- vapply(split(x$con, x$tide_gauge_name), function(k) {
  all(c("M2", "S2", "N2", "K1", "O1") %in% k)
}, logical(1))
gauges <- gauges[gauges$tide_gauge_name %in% names(complete)[complete], ]

m2 <- x[x$con == "M2", ]
m2 <- m2[match(gauges$tide_gauge_name, m2$tide_gauge_name), ]
gauges$m2_amp   <- m2$amp / 100
gauges$m2_phase <- m2$pha %% 360

# ---- One record per site -------------------------------------------------------
# National operators first, then records without quality flags, then the longest
priority <- c("BODC", "REFMAR", "NHS", "MI_C", "RWS_HIST", "BfG", "SMHI",
              "FMI", "DMI", "ISPRA", "IEO", "CCO", "UHSLC_RQ", "UHSLC_FD")
rank <- match(gauges$source, priority, nomatch = length(priority) + 1)
gauges <- gauges[order(rank, gauges$record_quality != "No obvious issues",
                       -gauges$years_of_obs, gauges$tide_gauge_name), ]

distance_km <- function(i, j) {
  pkg$.haversine_km(gauges$lat[i], gauges$lon[i], gauges$lat[j], gauges$lon[j])
}
n <- nrow(gauges)
keep <- logical(n)
disagree <- rep(FALSE, n)
for (i in seq_len(n)) {
  kept <- which(keep)
  near <- kept[distance_km(i, kept) < 2]
  if (length(near) == 0) {
    keep[i] <- TRUE
  } else if (gauges$m2_amp[i] > 0.1) {
    # report records of one site whose M2 timing disagrees
    d <- abs((gauges$m2_phase[i] - gauges$m2_phase[near] + 180) %% 360 - 180)
    for (k in which(d > 10)) {
      message(sprintf("Check: %s and %s differ by %.0f deg in M2",
                      gauges$tide_gauge_name[i],
                      gauges$tide_gauge_name[near[k]], d[k]))
    }
  }
}
gauges <- gauges[keep, ]
gauges <- gauges[order(gauges$country, gauges$tide_gauge_name), ]

# ---- Names ---------------------------------------------------------------------
# GESLA ids look like "place_name-code-country-provider"
label <- tools::toTitleCase(gsub("_", " ", sub("-.*$", "", gauges$tide_gauge_name)))
dup <- label %in% label[duplicated(label)]
label[dup] <- paste0(label[dup], " (", gauges$country[dup], ")")
label <- make.unique(label, sep = " ")

ports <- lapply(seq_len(nrow(gauges)), function(i) {
  g <- gauges[i, ]
  k <- x[x$tide_gauge_name == g$tide_gauge_name, ]
  entry <- list(lat = round(g$lat, 4), lon = round(g$lon, 4), Z0 = 0)
  for (cn in constituents) {
    row <- k[k$con == cn, ]
    # TICON-4 sets constituents it could not resolve to zero
    if (nrow(row) == 1 && (row$amp > 0 || cn %in% c("M2", "S2"))) {
      entry[[cn]] <- c(round(row$amp / 100, 4), round(row$pha %% 360, 2))
    }
  }
  c(entry, list(country = g$country, gauge_id = g$tide_gauge_name,
                years = g$years_of_obs,
                first_year = as.integer(substr(g$start_date, 7, 10)),
                last_year  = as.integer(substr(g$end_date, 7, 10))))
})
names(ports) <- label

# ---- Z0: mean sea level above approximate Lowest Astronomical Tide -----------
# Predict with the package's own predictor over 19 years (one nodal cycle) at
# 30-minute steps. A unit amplitude at phase 0 and 90 degrees gives the two
# basis series of each constituent, so each station is one matrix product.
times <- seq(as.POSIXct("2017-01-01", tz = "UTC"),
             as.POSIXct("2036-01-01", tz = "UTC") - 1800, by = 1800)
basis <- function(phase) {
  vapply(constituents, function(cn) {
    unit <- list(Z0 = 0)
    unit[[cn]] <- c(1, phase)
    pkg$.predict_harmonic_heights(times, unit)
  }, numeric(length(times)))
}
b0  <- basis(0)
b90 <- basis(90)
for (i in seq_along(ports)) {
  amp <- phase <- stats::setNames(numeric(length(constituents)), constituents)
  for (cn in intersect(constituents, names(ports[[i]]))) {
    amp[[cn]]   <- ports[[i]][[cn]][1]
    phase[[cn]] <- ports[[i]][[cn]][2] * pi / 180
  }
  h <- b0 %*% (amp * cos(phase)) + b90 %*% (amp * sin(phase))
  ports[[i]]$Z0 <- round(-min(h), 3)
}

.harmonic_ports <- ports
save(.harmonic_ports, file = "R/sysdata.rda", compress = "xz", version = 2)
message(length(ports), " gauges written to R/sysdata.rda (",
        round(file.size("R/sysdata.rda") / 1024), " KB)")
