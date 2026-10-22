# Synthetic regular-grid result shaped like a predict_oyster() result
.map_grid_result <- function(n_lon = 20, n_lat = 14, evidence = FALSE, seed = 11) {
  set.seed(seed)
  g <- expand.grid(lon = seq(-9.20, by = 0.004, length.out = n_lon),
                   lat = seq(53.10, by = 0.004, length.out = n_lat))
  g$suitability <- round(stats::runif(nrow(g)), 4)
  g$excluded <- g$suitability < 0.06
  g$suitability_class <- as.character(cut(g$suitability, c(-1, .2, .45, .7, 2),
                                          c("Very Low", "Low", "Moderate", "High"),
                                          right = FALSE))
  g$suitability_class[g$excluded] <- "Excluded"
  g$limiting_factors <- sample(c("depth", "shear_stress, depth", "sediment_type",
                                 "chlorophyll_a", "salinity", NA), nrow(g), TRUE)
  g$n_layers_scored <- 5L
  if (evidence) {
    g$confidence <- round(stats::runif(nrow(g)), 3)
    ins <- g$confidence < 0.2 & !g$excluded
    g$suitability[ins] <- NA
    g$suitability_class[ins] <- "Insufficient data"
  }
  attr(g, "species") <- "ostrea_edulis"
  g
}
