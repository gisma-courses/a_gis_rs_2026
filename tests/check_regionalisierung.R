# Regression mit den Kursdaten: leere Rasterränder dürfen keine Zellen verlieren.
library(terra)
library(sf)
library(supercells)
repo <- normalizePath(".")
tmp <- tempfile("regionalisierung-", tmpdir = "/tmp")
dir.create(tmp)
archive <- file.path(repo, "assets/block2_landschaftsmuster.zip")
prefix <- "block2_landschaftsmuster/"
inputs <- c("data/aoi.gpkg", "data/clc5_2018.gpkg", "data/hoehe_30m.tif",
            "output/ndvi_reihe.tif", "output/ndvi_banddaten.csv")
unzip(archive, files = paste0(prefix, inputs), exdir = tmp)
setwd(file.path(tmp, "block2_landschaftsmuster"))

source(file.path(repo, "scripts/block2_06_landschaftsregionen.R"))
windows <- rast("output/landschaftsregionen/250m/fenster_ids.tif")
valid_windows <- !is.na(values(windows, mat = FALSE))
stopifnot(sum(valid_windows) == 213)
for (variant in c("anteil", "anteil_und_rand")) {
  regions <- rast(paste0("output/landschaftsregionen/250m/", variant, "_ids.tif"))
  stopifnot(compareGeom(windows, regions),
            identical(!is.na(values(regions, mat = FALSE)), valid_windows))
}

source(file.path(repo, "scripts/block2_07_ndvi_regionen.R"))
ndvi_segmentieren(zentrieren = TRUE)
ndvi_segmentieren(abgrenzung = "start")
ndvi <- rast("output/ndvi_reihe.tif")
valid_pixels <- rowSums(is.finite(values(ndvi))) == nlyr(ndvi)
stopifnot(sum(valid_pixels) == 162986)
for (mode in c("niveau_alle", "form_alle", "niveau_start")) {
  folder <- file.path("output/ndvi_segmente", mode)
  stats <- read.csv(file.path(folder, "variantenvergleich.csv"))
  stopifnot(nrow(stats) == 3, all(stats$n_pixel == sum(valid_pixels)))
  for (variant in stats$variante) {
    ids <- rast(file.path(folder, paste0(variant, "_ids.tif")))
    stopifnot(compareGeom(ndvi[[1]], ids),
              identical(!is.na(values(ids, mat = FALSE)), valid_pixels))
  }
}
source(file.path(repo, "scripts/block2_08_regionen_vergleichen.R"))
summary <- read.csv("output/regionenvergleich/250m/abgrenzungen.csv")
stopifnot(nrow(summary) == 4, length(unique(summary$n_wald_paar)) == 1)
cat("PASS: complete coverage of course windows and pixels, all NDVI modes, region comparison\n")
