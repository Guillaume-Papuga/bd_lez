## data meteo (temp and rain) as a covariable

library(dplyr)
library(tidyr)
library(readr)

dm <- data_meteo_processed
View(dm)

stations <- c("mont", "prad", "mtp", "vill")
p <- 2   # exposant de la distance

cols <- grep("^(dist|temp|rain)_", names(dm), value = TRUE)

# valeurs que R ne sait pas lire comme nombre (hors vrais NA)
lapply(dm[cols], function(x) {
  x <- as.character(x)
  unique(x[is.na(suppressWarnings(as.numeric(x))) & !is.na(x)])
})

# Matrices (une colonne par station)
D <- as.matrix(dm[paste0("dist_",  stations)])
Tm <- as.matrix(dm[paste0("temp_",  stations)])
Rm <- as.matrix(dm[paste0("rain_",  stations)])

# Poids = 1 / distance^p (distance plancher à 1 m pour éviter /0)
W <- 1 / pmax(D, 1)^p

# Moyenne pondérée qui ignore les NA
idw <- function(X, W) {
  W[is.na(X)] <- 0
  X[is.na(X)] <- 0
  rowSums(W * X) / rowSums(W)
}

df <- df %>%
  mutate(
    temp_pond = idw(T, W),
    rain_pond = idw(R, W)
  )

write_csv(df, "transects_meteo_pond.csv")